/**
 * Holochain Type Definitions for Host Function Input/Output
 *
 * This file contains TypeScript type definitions for Holochain types.
 * Types are imported from @holochain/client when available, with additional
 * types defined for host function implementation based on Rust definitions from:
 * https://github.com/holochain/holochain/blob/main/crates/holochain_zome_types/
 * https://github.com/holochain/holochain/blob/main/crates/holochain_integrity_types/
 */

// ============================================================================
// Imports and Re-exports from @holochain/client
// ============================================================================

// Hash types
import type {
  HoloHash,
  AgentPubKey,
  ActionHash,
  EntryHash,
  DnaHash,
  AnyDhtHash,
  ExternalHash,
  Signature,
  CellId,
  Timestamp,
  HoloHashed,
} from '@holochain/client';

// Action types - ActionType is imported as value (used in type guards)
import { ActionType } from '@holochain/client';
import type {
  Action,
  SignedAction,
  SignedActionHashed,
  ActionHashed,
  Create,
  Update,
  Delete,
  CreateLink,
  DeleteLink,
  Dna as DnaAction,
  AgentValidationPkg,
  InitZomesComplete,
  OpenChain,
  CloseChain,
} from '@holochain/client';

/**
 * NewEntryAction - Create or Update, the two action variants that create a
 * new entry.
 *
 * @holochain/client 0.21.0 no longer exports this union (nor does its
 * `ActionData` union include `Create`/`Update` at all - see the note on
 * `Action` below), so it is redefined here from the two variant interfaces
 * it still exports.
 */
export type NewEntryAction = Create | Update;

// Entry types
import type {
  Entry,
  EntryType,
  AppEntryDef,
  EntryVisibility as ClientEntryVisibility,
  EntryDhtStatus as ClientEntryDhtStatus,
  EntryDetails as ClientEntryDetails,
} from '@holochain/client';

// Record types
import type {
  Record,
  RecordEntry as ClientRecordEntry,
  RecordDetails as ClientRecordDetails,
} from '@holochain/client';

// Link types
import type {
  Link,
  AnyLinkableHash as ClientAnyLinkableHash,
  LinkType as ClientLinkType,
  LinkTag,
  ZomeIndex,
} from '@holochain/client';

// Details types
import { DetailsType } from '@holochain/client';
import type {
  Details as ClientDetails,
} from '@holochain/client';

// Utilities - these are values not types, import directly
import {
  encodeHashToBase64,
  decodeHashFromBase64,
} from '@holochain/client';

// Re-export hash types
export type {
  HoloHash,
  AgentPubKey,
  ActionHash,
  EntryHash,
  DnaHash,
  AnyDhtHash,
  ExternalHash,
  Signature,
  CellId,
  Timestamp,
  HoloHashed,
};

// Re-export Action types
export type {
  Action,
  SignedAction,
  SignedActionHashed,
  ActionHashed,
  Create,
  Update,
  Delete,
  CreateLink,
  DeleteLink,
  OpenChain,
  CloseChain,
};
export { ActionType };

/**
 * MigrationTarget - the wire-format target of a chain migration
 * (`CloseChain.new_target` / `OpenChain.prev_target`).
 *
 * @holochain/client 0.21.0 types this as `DnaHash | AgentPubKey` (both plain
 * `Uint8Array` aliases - see `node_modules/@holochain/client/lib/types.d.ts`),
 * which loses the discriminant entirely. That's a client-js gap like the
 * Create/Update omission from `ActionData` documented below: the real Rust
 * type (`holochain_integrity_types::action::MigrationTarget`) derives
 * `Serialize`/`Deserialize` with no `#[serde(...)]` override, so serde's
 * default (externally tagged) enum representation applies, producing
 * `{"Dna": <DnaHash>}` or `{"Agent": <AgentPubKey>}` on the wire. This
 * redefines it correctly so callers can narrow on the tag.
 */
export type MigrationTarget = { Dna: DnaHash } | { Agent: AgentPubKey };

/**
 * Type guard for CloseChain action
 */
export function isCloseChainAction(action: Action): action is Action & { data: CloseChain } {
  return action.data.type === ActionType.CloseChain;
}

// Re-export Entry types
export type {
  Entry,
  EntryType,
  AppEntryDef,
  LinkTag,
  ZomeIndex,
};

// Re-export Record and Link types
export type { Record, Link };

// Re-export Details types
export { DetailsType };

// Re-export utilities
export { encodeHashToBase64, decodeHashFromBase64 };

// ============================================================================
// Action Format Type Aliases
// ============================================================================

/**
 * WireAction - Action format used in network/WASM communication
 *
 * This is the format that comes from @holochain/client and is used when
 * communicating with Holochain or encoding/decoding for WASM.
 *
 * Holochain 0.7 (`@holochain/client` 0.21.0) splits an action into
 * `{ header, data }`: `header` carries the fields common to every variant
 * (`author`, `timestamp`, `action_seq`, `prev_action`), and `data` carries
 * the per-variant payload tagged with `data.type` (the `ActionType` enum
 * discriminant, e.g. `ActionType.Create`).
 *
 * Note: The storage layer uses a different format (StoredAction) with string literals.
 * See `storage/types.ts` for the storage format.
 */
export type WireAction = Action;

/**
 * WireSignedActionHashed - SignedActionHashed using wire format
 */
export type WireSignedActionHashed = SignedActionHashed;

// ============================================================================
// Chain and Entry Types (HWC-specific extensions)
// ============================================================================

/**
 * Chain top ordering for action creation
 */
export type ChainTopOrdering = 'Strict' | 'Relaxed';

/**
 * Entry visibility - use string literals for internal representation
 * Compatible with ClientEntryVisibility from @holochain/client
 */
export type EntryVisibility = ClientEntryVisibility;

/**
 * Get strategy for retrieval operations
 */
export type GetStrategy = 'Network' | 'Local';

/**
 * Options for get operations
 */
export interface GetOptions {
  strategy: GetStrategy;
}

/**
 * App entry definition location
 */
export interface AppEntryDefLocation {
  zome_index: number;
  entry_def_index: number;
}

/**
 * Entry definition location (discriminated union)
 */
export type EntryDefLocation =
  | { App: AppEntryDefLocation }
  | 'CapClaim'
  | 'CapGrant';

/**
 * Entry definition ID
 *
 * Source: holochain/crates/holochain_integrity_types/src/entry_def.rs
 * ```rust
 * pub const EntryDefId = {
  u8: 5,
} as const;
type EntryDefId = (typeof EntryDefId)[keyof typeof EntryDefId];

/**
 * All entry definitions for an integrity zome
 *
 * Source: holochain/crates/holochain_integrity_types/src/entry_def.rs
 * ```rust
 * pub struct EntryDefs(pub Vec<EntryDef>);
 * ```
 */
export type EntryDefs = EntryDef[];

/**
 * Result from entry_defs callback
 *
 * Source: holochain/crates/holochain_integrity_types/src/entry_def.rs
 * ```rust
 * pub enum EntryDefsCallbackResult {
 *     Defs(EntryDefs),
 * }
 * ```
 */
export interface EntryDefsCallbackResult {
  Defs: EntryDefs;
}

// ============================================================================
// CRUD Operation Input Types
// ============================================================================

/**
 * Input for create_entry host function
 */
export interface CreateInput {
  entry_location: EntryDefLocation;
  entry_visibility: EntryVisibility;
  entry: Entry;
  chain_top_ordering: ChainTopOrdering;
}

/**
 * Input for update host function
 */
export interface UpdateInput {
  original_action_address: ActionHash;
  entry: Entry;
  chain_top_ordering: ChainTopOrdering;
}

/**
 * Input for delete/delete_entry host function
 */
export interface DeleteInput {
  deletes_action_hash: ActionHash;
  chain_top_ordering: ChainTopOrdering;
}

/**
 * Input for get host function
 */
export interface GetInput {
  any_dht_hash: AnyDhtHash;
  get_options: GetOptions;
}

// ============================================================================
// Link Operation Input Types
// ============================================================================

/**
 * Any linkable hash (EntryHash, ActionHash, or ExternalHash)
 * Using the type from @holochain/client
 */
export type AnyLinkableHash = ClientAnyLinkableHash;

/**
 * Link type filter for get_links
 */
export type LinkTypeFilter =
  | { Type: Array<[number, number[]]> }  // [zome_index, [link_types]]
  | { Dependencies: number[] };          // [zome_indices]

/**
 * Input for create_link host function
 */
export interface CreateLinkInput {
  base_address: AnyLinkableHash;
  target_address: AnyLinkableHash;
  zome_index: number;
  link_type: number;
  tag: Uint8Array;
  chain_top_ordering: ChainTopOrdering;
}

/**
 * Input for delete_link host function
 */
export interface DeleteLinkInput {
  address: ActionHash;
  chain_top_ordering: ChainTopOrdering;
  get_options: GetOptions;
}

/**
 * Input for get_links host function
 */
export interface GetLinksInput {
  base_address: AnyLinkableHash;
  link_type: LinkTypeFilter;
  get_options: GetOptions;
  tag_prefix?: Uint8Array;
  after?: Timestamp;
  before?: Timestamp;
  author?: AgentPubKey;
}

// ============================================================================
// Must Get Input Types (Newtypes)
// ============================================================================

/**
 * Input for must_get_entry host function
 */
export type MustGetEntryInput = EntryHash;

/**
 * Input for must_get_action host function
 */
export type MustGetActionInput = ActionHash;

// ============================================================================
// Signal Types
// ============================================================================

/**
 * App signal payload (ExternIO wrapper - msgpack-encoded bytes)
 */
export type AppSignal = Uint8Array;

// ============================================================================
// Retrieval Operation Return Types
// ============================================================================

/**
 * Record entry variants - compatible with @holochain/client RecordEntry
 * Note: Client uses { Hidden: void } etc, we use string for simplicity in HWC
 */
export type RecordEntry = ClientRecordEntry;

/**
 * Validation status for records
 */
export type ValidationStatus =
  | 'Valid'
  | 'Invalid'
  | 'Rejected'
  | 'Abandoned';

/**
 * Entry DHT status - compatible with @holochain/client EntryDhtStatus
 */
export type EntryDhtStatus = 'live' | 'dead';

/**
 * Record details (returned by get_details for ActionHash)
 * Using client type for consistency
 */
export type RecordDetails = ClientRecordDetails;

/**
 * Entry details (returned by get_details for EntryHash)
 * Using client type for consistency
 */
export type EntryDetails = ClientEntryDetails;

/**
 * Details union type (returned by get_details)
 * Note: @holochain/client uses DetailsType enum with type/content pattern
 */
export type Details = ClientDetails;

/**
 * Link details (returned by get_link_details)
 * Each element is: [CreateLink action, [DeleteLink actions]]
 */
export type LinkDetails = Array<[SignedActionHashed, SignedActionHashed[]]>;

// ============================================================================
// Hash Type Detection Utilities
// ============================================================================

/**
 * Hash prefixes from Holochain
 * Source: holochain/crates/holo_hash/src/hash_type/primitive.rs
 */
const ENTRY_PREFIX = [0x84, 0x21, 0x24]; // uhCEk [132, 33, 36]
const ACTION_PREFIX = [0x84, 0x29, 0x24]; // uhCkk [132, 41, 36]
const AGENT_PREFIX = [0x84, 0x20, 0x24]; // uhCAk [132, 32, 36] - treated as entry

/**
 * Check if a hash is an entry hash (or agent hash, which is treated as entry)
 */
export function isEntryHash(hash: Uint8Array): boolean {
  if (hash.length < 3) return false;
  return (
    (hash[0] === ENTRY_PREFIX[0] && hash[1] === ENTRY_PREFIX[1] && hash[2] === ENTRY_PREFIX[2]) ||
    (hash[0] === AGENT_PREFIX[0] && hash[1] === AGENT_PREFIX[1] && hash[2] === AGENT_PREFIX[2])
  );
}

/**
 * Check if a hash is an action hash
 */
export function isActionHash(hash: Uint8Array): boolean {
  if (hash.length < 3) return false;
  return hash[0] === ACTION_PREFIX[0] && hash[1] === ACTION_PREFIX[1] && hash[2] === ACTION_PREFIX[2];
}

/**
 * Type guard for AgentPubKey (39-byte Uint8Array with AGENT_PREFIX)
 */
export function isAgentPubKey(value: unknown): value is AgentPubKey {
  if (!isUint8Array(value) || value.length !== 39) return false;
  return value[0] === AGENT_PREFIX[0] && value[1] === AGENT_PREFIX[1] && value[2] === AGENT_PREFIX[2];
}

/**
 * Extract the raw 32-byte Ed25519 public key from a 39-byte AgentPubKey
 *
 * The AgentPubKey type guarantees this is a valid 39-byte prefixed key,
 * so no runtime validation is needed.
 */
export function extractEd25519PubKey(agentPubKey: AgentPubKey): Uint8Array {
  // HoloHash format: 3-byte prefix + 32-byte key + 4-byte DHT location
  return agentPubKey.slice(3, 35);
}

/**
 * Hash type enum for dispatch
 */
export type HashType = 'Entry' | 'Action' | 'Unknown';

/**
 * Determine the type of a hash from its prefix
 */
export function getHashType(hash: Uint8Array): HashType {
  if (isActionHash(hash)) return 'Action';
  if (isEntryHash(hash)) return 'Entry';
  return 'Unknown';
}

// ============================================================================
// Action Type Guards
// ============================================================================
//
// Holochain 0.7 / @holochain/client 0.21.0 splits `Action` into
// `{ header, data }`, where `data.type` (the `ActionType` enum) carries the
// variant discriminant. Unlike the pre-0.7 flat `Action` shape, the
// Create/Update guards below return `boolean` rather than `action is X`
// type predicates: client-js 0.21.0's exported `ActionData` union itself
// omits `Create` and `Update` (confirmed against
// `node_modules/@holochain/client/lib/hdk/action.d.ts` - a client-js gap,
// since the underlying Rust `ActionData` enum and the `ActionType` enum
// both do include them). Two consequences of that gap, both worked around
// below:
//   1. `Create`/`Update` cannot be used as `action is` narrowing targets for
//      `action.data` (TS2739: not assignable to `Action`). Callers that
//      need the variant-specific fields should narrow with `isNewEntryAction`
//      and then read through `action.data as <Variant>` (see `newEntryHash`).
//   2. `action.data.type === ActionType.Create` does not even type-check as
//      a plain boolean expression: since `ActionType.Create` has zero
//      overlap with the narrowed (Create/Update-less) `data.type` union, TS
//      flags it as an unintentional comparison (TS2367). Widening back to
//      the full `ActionType` enum with a cast before comparing sidesteps
//      this without erasing the type to `any`/`unknown`.

/**
 * Type guard for Create action
 */
export function isCreateAction(action: Action): boolean {
  return (action.data.type as ActionType) === ActionType.Create;
}

/**
 * Type guard for Update action
 */
export function isUpdateAction(action: Action): boolean {
  return (action.data.type as ActionType) === ActionType.Update;
}

/**
 * Type guard for Delete action
 */
export function isDeleteAction(action: Action): action is Action & { data: Delete } {
  return action.data.type === ActionType.Delete;
}

/**
 * Type guard for CreateLink action
 */
export function isCreateLinkAction(action: Action): action is Action & { data: CreateLink } {
  return action.data.type === ActionType.CreateLink;
}

/**
 * Type guard for DeleteLink action
 */
export function isDeleteLinkAction(action: Action): action is Action & { data: DeleteLink } {
  return action.data.type === ActionType.DeleteLink;
}

/**
 * Type guard for NewEntryAction (Create or Update - actions that create entries)
 */
export function isNewEntryAction(action: Action): boolean {
  const type = action.data.type as ActionType;
  return type === ActionType.Create || type === ActionType.Update;
}

/**
 * Type guard for Dna action
 */
export function isDnaAction(action: Action): action is Action & { data: DnaAction } {
  return action.data.type === ActionType.Dna;
}

/**
 * Type guard for AgentValidationPkg action
 */
export function isAgentValidationPkgAction(
  action: Action
): action is Action & { data: AgentValidationPkg } {
  return action.data.type === ActionType.AgentValidationPkg;
}

/**
 * Type guard for InitZomesComplete action
 */
export function isInitZomesCompleteAction(
  action: Action
): action is Action & { data: InitZomesComplete } {
  return action.data.type === ActionType.InitZomesComplete;
}

/**
 * Entry hash for Create/Update actions, else null.
 *
 * `Create` and `Update` cannot be used as an `action is` narrowing target
 * (see note above), so this reads through an explicit cast once
 * `isNewEntryAction` has confirmed the variant. `ActionData` (the type of
 * `action.data`) doesn't sufficiently overlap with `Create | Update` for a
 * direct cast either (same client-js gap), hence the `unknown` bounce.
 */
export function newEntryHash(action: Action): EntryHash | null {
  return isNewEntryAction(action)
    ? (action.data as unknown as Create | Update).entry_hash
    : null;
}

// ============================================================================
// Utility Type Guards
// ============================================================================

/**
 * Type guard for Uint8Array
 */
export function isUint8Array(value: unknown): value is Uint8Array {
  return value instanceof Uint8Array;
}

/**
 * Type guard for HoloHash (any 39-byte Uint8Array with valid prefix)
 */
export function isHoloHash(value: unknown): value is HoloHash {
  return isUint8Array(value) && value.length === 39;
}

/**
 * Type guard for CellId (tuple of [DnaHash, AgentPubKey])
 */
export function isCellId(value: unknown): value is CellId {
  if (!Array.isArray(value) || value.length !== 2) return false;
  return isHoloHash(value[0]) && isHoloHash(value[1]);
}
