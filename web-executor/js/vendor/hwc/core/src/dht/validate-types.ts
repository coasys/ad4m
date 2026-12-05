/**
 * Validation Callback Types
 *
 * Types for the validate callback result and unresolved dependencies,
 * matching Holochain's holochain_integrity_types/src/validate.rs
 */

import type { AgentPubKey } from "@holochain/client";

/**
 * Result of a validate callback invocation.
 *
 * Externally tagged enum matching Rust's ValidateCallbackResult.
 */
export type ValidateCallbackResult =
  | "Valid"
  | { Invalid: string }
  | { UnresolvedDependencies: UnresolvedDependencies };

/**
 * Unresolved dependencies that are either a set of hashes
 * or an agent activity query.
 *
 * Externally tagged enum matching Rust's UnresolvedDependencies.
 */
export type UnresolvedDependencies =
  | { Hashes: Uint8Array[] }
  | { AgentActivity: [AgentPubKey, ChainFilter] };

/**
 * Chain filter for agent activity queries.
 *
 * Matches Rust's `holochain_integrity_types::chain::ChainFilter` (tag
 * `holochain-0.7.0-rc.5`): `chain_top` plus `limit_conditions` - the 0.7
 * rename/restructure of the pre-0.7 `filters: ChainFilters` field (see
 * {@link LimitConditions}). `include_cached_entries` is part of the real
 * struct too; HWC's `must_get_agent_activity` host fn doesn't act on it
 * (it always requests `include_cached_entries: false` over the network), so
 * it's typed but optional here.
 */
export interface ChainFilter {
  chain_top: Uint8Array;
  limit_conditions: LimitConditions;
  include_cached_entries?: boolean;
}

/**
 * When to stop walking the chain backward from `chain_top`.
 *
 * Matches Rust's `holochain_integrity_types::chain::LimitConditions` - the
 * 0.7 rename/restructure of the pre-0.7 `ChainFilters` enum (which only had
 * `Until`/`Take`). Externally tagged (serde default); `ToGenesis` (the
 * default) is a unit variant serializing as the bare string `"ToGenesis"`.
 */
export type LimitConditions =
  | "ToGenesis"
  | { Take: number }
  | { UntilTimestamp: number }
  | { UntilHash: Uint8Array };
