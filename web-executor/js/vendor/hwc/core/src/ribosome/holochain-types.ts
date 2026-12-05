/**
 * TypeScript types matching Holochain's Rust types
 * Based on holochain_integrity_types and holochain_zome_types
 *
 * Trimmed to the subset actually imported from this file: `Entry`
 * (host-fn/entry-utils.ts), `Record` and `RecordEntry` (host-fn/get.ts,
 * host-fn/query.ts). This file previously also carried a flat 0.6-era
 * `Action` union (with `weight` fields and a comment claiming `prev_action`
 * is omitted when `None`, which is backwards for 0.7) that nothing here
 * imports - see packages/core/src/types/holochain-types.ts for the
 * actively-maintained 0.7 action/type set (sourced from @holochain/client)
 * used by the rest of this package. `ActionHashed.content` below is
 * `unknown` because every caller of `Record` in this package builds/reads
 * it through an `unknown` cast rather than relying on a typed action shape
 * here.
 */

// ============================================================================
// EntryType (from holochain_integrity_types/src/action.rs)
// ============================================================================

export interface AppEntryDef {
  entry_index: number;  // u8
  zome_index: number;   // u8
  visibility: EntryVisibility;
}

export type EntryVisibility = "Public" | "Private";

export type EntryType =
  | "AgentPubKey"              // Unit variant
  | "CapClaim"                 // Unit variant
  | "CapGrant"                 // Unit variant
  | { App: AppEntryDef };      // Newtype variant

// ============================================================================
// Entry (from holochain_integrity_types/src/entry.rs)
//
// Source: holochain/crates/holochain_integrity_types/src/entry.rs
// Rust definition:
//   #[serde(tag = "entry_type", content = "entry")]
//   pub enum Entry {
//       Agent(AgentPubKey),
//       App(AppEntryBytes),
//       CounterSign(Box<CounterSigningSessionData>, AppEntryBytes),
//       CapClaim(CapClaimEntry),
//       CapGrant(CapGrantEntry),
//   }
//
// This uses serde's internally tagged enum format, which serializes as:
//   { "entry_type": "Agent", "entry": <AgentPubKey> }
//   { "entry_type": "App", "entry": <AppEntryBytes> }
// ============================================================================

export type Entry =
  | { entry_type: "Agent"; entry: Uint8Array }              // Agent(AgentPubKey)
  | { entry_type: "App"; entry: Uint8Array }                // App(AppEntryBytes)
  | { entry_type: "CapClaim"; entry: any }                  // CapClaim(CapClaimEntry)
  | { entry_type: "CapGrant"; entry: any };                 // CapGrant(CapGrantEntry)

// ============================================================================
// RecordEntry (from holochain_integrity_types/src/record.rs)
//
// 0.7 wire variants serialize as bare strings for the unit cases: "Hidden",
// "NA" (not "NotApplicable" - see commit ced444f), "NotStored".
// ============================================================================

export type RecordEntry =
  | { Present: Entry }
  | "Hidden"
  | "NA"
  | "NotStored";

// ============================================================================
// Record structures (from holochain_integrity_types/src/record.rs)
// ============================================================================

/**
 * ActionHashed
 */
export interface ActionHashed {
  content: unknown;  // Action - callers cast through `unknown`, see file header
  hash: Uint8Array;  // ActionHash (39 bytes)
}

/**
 * SignedActionHashed
 */
export interface SignedActionHashed {
  hashed: ActionHashed;
  signature: Uint8Array;  // Signature (64 bytes)
}

/**
 * Record (the main structure returned by query, get, etc.)
 */
export interface Record {
  signed_action: SignedActionHashed;
  entry: RecordEntry;
}
