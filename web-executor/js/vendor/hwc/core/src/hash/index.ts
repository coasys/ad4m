/**
 * Hash Module
 *
 * Provides Blake2b hashing utilities for Holochain compatibility.
 * Uses @holochain/client library functions where available.
 *
 * Why we need these functions (vs just using @holochain/client):
 * - @holochain/client's hashFromContentAndType() always msgpack-encodes content before hashing
 * - We need to hash pre-encoded bytes (from WASM, with specific field ordering for actions)
 * - blake2b256() gives us direct access to hash raw bytes
 */

import { blake2b } from 'blakejs';
import { encode } from '@msgpack/msgpack';
import {
  hashFrom32AndType,
  dhtLocationFrom32,
  HASH_TYPE_PREFIX,
  HoloHashType,
  ActionType,
  ChainOpType,
  type Action,
  type EntryHash,
  type ActionHash,
  type DnaHash,
  type DhtOpHash,
} from '@holochain/client';
import { serializeAction } from '../types/holochain-serialization.ts';
import type { SerializableAction } from '../types/holochain-serialization.ts';
import { orderAction } from '../dht/op-serialization.ts';

// Re-export library functions and types
export { hashFrom32AndType, dhtLocationFrom32, HASH_TYPE_PREFIX, HoloHashType, ActionType, ChainOpType };
export type { EntryHash, ActionHash, DnaHash, DhtOpHash, Action };

// Re-export serialization types for convenience
export { serializeAction };
export type { SerializableAction };

// ============================================================================
// BLAKE2b Functions (thin wrappers for direct byte hashing)
// ============================================================================

/**
 * Compute BLAKE2b-256 hash (32 bytes output)
 *
 * Used when we need to hash raw bytes directly (e.g., entry content
 * that's already msgpack-encoded by the zome).
 *
 * @param data - Input data to hash
 * @returns 32-byte hash
 */
export function blake2b256(data: Uint8Array): Uint8Array {
  return blake2b(data, undefined, 32);
}

// ============================================================================
// Entry Hash Computation
// ============================================================================

/**
 * Compute EntryHash for an App entry
 *
 * Holochain computes App entry hashes by:
 * 1. Wrapping the content in the Entry enum: { entry_type: "App", entry: <content> }
 * 2. Serializing with msgpack
 * 3. Hashing with Blake2b-256
 * 4. Wrapping as HoloHash with Entry type
 *
 * @param entryContent - Raw entry content bytes (msgpack-encoded app data)
 * @returns 39-byte EntryHash
 */
export function computeAppEntryHash(entryContent: Uint8Array): EntryHash {
  // Wrap in Entry::App format with internal tagging
  // Rust serde uses #[serde(tag = "entry_type", content = "entry")]
  // which produces {"entry_type": "App", "entry": <bytes>}
  const entryStruct = {
    entry_type: "App",
    entry: entryContent,
  };

  // Serialize the Entry enum
  const serialized = encode(entryStruct);
  const serializedArray = new Uint8Array(serialized);

  // Hash the serialized Entry
  const hash32 = blake2b256(serializedArray);

  return hashFrom32AndType(hash32, HoloHashType.Entry) as EntryHash;
}

/**
 * Compute EntryHash for any entry variant.
 *
 * Same as `computeAppEntryHash` but for non-App variants: hash the
 * serialized `{ entry_type, entry }` struct. `entry` is the decoded
 * content (bytes for App/Agent, a map for CapClaim/CapGrant).
 */
export function computeEntryHash(entryType: string, entry: unknown): EntryHash {
  const serialized = encode({ entry_type: entryType, entry });
  const hash32 = blake2b256(new Uint8Array(serialized));
  return hashFrom32AndType(hash32, HoloHashType.Entry) as EntryHash;
}

/**
 * Compute EntryHash for an Agent entry
 *
 * For Agent entries, Holochain does NOT hash the content.
 * Instead, the EntryHash is the AgentPubKey retyped with Entry prefix.
 * The 32-byte core remains the same, only the 3-byte prefix changes.
 *
 * @param agentPubKey - 39-byte AgentPubKey
 * @returns 39-byte EntryHash (same core as input, Entry prefix)
 */
export function computeAgentEntryHash(agentPubKey: Uint8Array): EntryHash {
  if (agentPubKey.length !== 39) {
    throw new Error(`AgentPubKey must be 39 bytes, got ${agentPubKey.length}`);
  }

  // Extract the 32-byte core (bytes 3-35)
  const core32 = agentPubKey.slice(3, 35);

  // Retype as EntryHash (uses Entry prefix, same DHT location)
  return hashFrom32AndType(core32, HoloHashType.Entry) as EntryHash;
}

// ============================================================================
// Action Hash Computation
// ============================================================================

/**
 * Compute ActionHash from SerializableAction
 *
 * This is the preferred method that uses properly typed and ordered serialization.
 * The action is serialized using Holochain's serde-compatible format.
 *
 * @param action - Action data matching Holochain's Rust types
 * @returns 39-byte ActionHash
 */
export function computeActionHashV2(action: SerializableAction): ActionHash {
  // Serialize using the type-safe serialization function
  const serialized = serializeAction(action);

  // Hash the serialized action
  const hash32 = blake2b256(serialized);
  return hashFrom32AndType(hash32, HoloHashType.Action) as ActionHash;
}

/**
 * Compute ActionHash from a 0.7 flat `Action` (the `@holochain/client`
 * type, `{ header, data }`).
 *
 * Matches Rust's `ActionHash::with_data_sync(&action)`: the hashing input is
 * `holochain_serialized_bytes::encode(&action)` over the flat `Action`
 * struct - the same field ordering `serializeAction`/`computeActionHashV2`
 * apply to the pre-0.7 `SerializableAction` shape, reused here via
 * `orderAction` (`../dht/op-serialization.ts`, Task 9/11's ordering
 * primitive) so any upstream `Action` object serializes byte-identically to
 * Rust's derive-generated order regardless of its own JS property insertion
 * order.
 *
 * @param action - A 0.7 `Action` (client-js shape)
 * @returns 39-byte ActionHash
 */
export function hashAction(action: Action): ActionHash {
  const serialized = new Uint8Array(encode(orderAction(action)));
  const hash32 = blake2b256(serialized);
  return hashFrom32AndType(hash32, HoloHashType.Action) as ActionHash;
}

/**
 * Compute the content-derived DhtOpHash for a `ChainOp` of `opType` carrying
 * `action`, without needing a full `ChainOp` in hand.
 *
 * Matches Rust's `ChainOpUniqueForm::op_hash(op_type, action)`
 * (`holochain_types::op`, tag `holochain-0.7.0-rc.5`): `ChainOpUniqueForm` is
 * an externally-tagged 9-variant enum, every variant borrowing the flat
 * `&Action` unchanged (entry and signature are deliberately excluded - the
 * signature is redundant with the action, and the entry is already addressed
 * by the action's `entry_hash`). Encoded, this becomes a single-key map
 * `{ <opType>: <ordered Action> }` - `ChainOpType`'s enum values already
 * match the Rust variant names exactly (see `dht-op-types.ts`), so `opType`
 * is used directly as the map key.
 *
 * The enum discriminant is what makes one action yield distinct op hashes
 * per op type (e.g. a `Create` action's `CreateRecord` and `AgentActivity`
 * ops hash differently despite sharing the same underlying action).
 *
 * @param opType - The `ChainOpType` discriminant (op variant)
 * @param action - The action carried by the op (borrowed, not re-signed)
 * @returns 39-byte DhtOpHash
 */
export function hashOp(opType: ChainOpType, action: Action): DhtOpHash {
  const uniqueForm = { [opType]: orderAction(action) };
  const serialized = new Uint8Array(encode(uniqueForm));
  const hash32 = blake2b256(serialized);
  return hashFrom32AndType(hash32, HoloHashType.DhtOp) as DhtOpHash;
}

// ============================================================================
// WASM Hash Computation
// ============================================================================

/**
 * Compute WasmHash from WASM bytes
 *
 * Holochain computes WASM hashes by:
 * 1. Hashing the raw WASM bytes with Blake2b-256
 * 2. Wrapping as HoloHash with Wasm type
 *
 * Note: Unlike other hashes, the WASM hash is computed from raw bytes,
 * not from a msgpack-serialized struct. See holochain_types/src/dna/wasm.rs
 * where TryFrom<&DnaWasm> for SerializedBytes just returns code.to_vec().
 *
 * @param wasmBytes - Raw WASM bytes
 * @returns 39-byte WasmHash
 */
export function computeWasmHash(wasmBytes: Uint8Array): Uint8Array {
  // Hash raw WASM bytes directly (not serialized as {code: bytes})
  const hash32 = blake2b256(wasmBytes);
  return hashFrom32AndType(hash32, HoloHashType.Wasm);
}

// ============================================================================
// DNA Hash Computation
// ============================================================================

/**
 * Integrity zome definition for DNA hash computation
 */
export interface IntegrityZomeForHash {
  name: string;
  wasmHash: Uint8Array;  // 39-byte WasmHash
  dependencies: string[];
}

/**
 * DNA modifiers for hash computation
 */
export interface DnaModifiersForHash {
  network_seed: string;
  properties: Uint8Array;  // Msgpack-encoded properties
}

/**
 * Compute DnaHash from DNA definition
 *
 * Holochain computes DNA hashes by:
 * 1. Creating a DnaDefHash structure containing only:
 *    - modifiers: { network_seed, properties }
 *    - integrity_zomes: [(name, { Wasm: { wasm_hash, dependencies } }), ...]
 * 2. Serializing with msgpack
 * 3. Hashing with Blake2b-256
 * 4. Wrapping as HoloHash with Dna type
 *
 * NOTE: Coordinator zomes are NOT included in the DNA hash.
 *
 * 0.7 shape (verified against `holochain_zome_types::dna_def::DnaDefHash` /
 * `zome::{IntegrityZomeDef, ZomeDef, WasmZomeDef}`, tag `holochain-0.7.0-rc.5`):
 * `ZomeDef` dropped `#[serde(untagged)]` - it is now a plain (externally
 * tagged) enum with variants `Wasm(WasmZomeDef)` / `Inline(InlineZomeDef)`,
 * so a WASM zome serializes as the single-key map `{ "Wasm": { wasm_hash,
 * dependencies } }` rather than the bare `{ wasm_hash, dependencies }` used
 * pre-0.7. `IntegrityZomeDef` is a one-field tuple struct wrapping `ZomeDef`
 * with no additional derive, so serde treats it as a newtype struct and
 * serializes it transparently as the inner `ZomeDef` - it contributes no
 * extra wrapping of its own. `WasmZomeDef`'s fields (`wasm_hash`,
 * `dependencies`) and `DnaModifiers`'s fields (`network_seed`, `properties`)
 * are unchanged from 0.6. See `hash.test.ts`'s
 * `computeDnaHash (0.7 tagged ZomeDef, hc-CLI fixture-anchored)` suite for
 * the byte-exact fixture verification against the real `hc dna hash` CLI.
 *
 * @param modifiers - DNA modifiers (network_seed, properties)
 * @param integrityZomes - Integrity zome definitions
 * @returns 39-byte DnaHash
 */
export function computeDnaHash(
  modifiers: DnaModifiersForHash,
  integrityZomes: IntegrityZomeForHash[]
): DnaHash {
  // Build the DnaDefHash structure.
  // In Rust (0.7), IntegrityZomeDef newtype-wraps ZomeDef::Wasm(WasmZomeDef
  // { wasm_hash, dependencies }). ZomeDef is now a plain externally-tagged
  // enum (no #[serde(untagged)]), so it serializes as { Wasm: WasmZomeDef }.
  const integrityZomesForHash = integrityZomes.map(zome => [
    zome.name,
    {
      Wasm: {
        wasm_hash: zome.wasmHash,
        dependencies: zome.dependencies,
      },
    }
  ]);

  // DnaModifiers in Rust has network_seed (String) and properties (SerializedBytes)
  // SerializedBytes serializes as raw bytes (the inner Vec<u8>)
  const dnaDefHash = {
    modifiers: {
      network_seed: modifiers.network_seed,
      properties: modifiers.properties,
    },
    integrity_zomes: integrityZomesForHash,
  };

  // Serialize with msgpack
  const serialized = encode(dnaDefHash);
  const serializedArray = new Uint8Array(serialized);

  // Hash with Blake2b-256
  const hash32 = blake2b256(serializedArray);

  // Return as DnaHash HoloHash
  return hashFrom32AndType(hash32, HoloHashType.Dna) as DnaHash;
}
