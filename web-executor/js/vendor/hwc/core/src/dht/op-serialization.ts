/**
 * Op Serialization for Linker (Holochain 0.7)
 *
 * Converts a TypeScript `ChainOp` (see `dht-op-types.ts`) into the exact
 * msgpack bytes Rust's `holochain_serialized_bytes::encode` produces for a
 * `DhtOp::ChainOp(Box<ChainOp>)`, so the h2hc-linker can decode it without
 * any special-casing on the TS side.
 *
 * Byte-level ground truth (verified against Task 3's Rust fixtures,
 * `.superpowers/sdd/31_PLAN/task-3-report.md`, by decoding the base64 with
 * `@msgpack/msgpack`):
 *
 * - The outer shape is `{ ChainOp: { <VariantName>: <payload> } }`.
 * - For the five single-field variants (`AgentActivity`, `DeleteEntry`,
 *   `DeleteRecord`, `CreateLink`, `DeleteLink`) the payload is the
 *   `SignedAction` map *directly* - serde collapses the 1-tuple, so it is
 *   NOT wrapped in a 1-element array. Confirmed: the decoded
 *   `AgentActivity` fixture is `{ ChainOp: { AgentActivity: { data,
 *   signature } } }`, not `{ AgentActivity: [{ data, signature }] }`.
 * - For the four entry-bearing variants (`CreateRecord`, `CreateEntry`,
 *   `UpdateEntry`, `UpdateRecord`) the payload is a 2-element array
 *   `[signedActionMap, opEntry]`. Confirmed: the decoded `CreateRecord`
 *   fixture is `{ ChainOp: { CreateRecord: [{ data, signature }, { Present:
 *   {...} }] } }`.
 * - `SignedAction` serializes as `{ data: <action>, signature: <bytes> }`
 *   (field order `data` then `signature`, matching the decoded fixtures).
 * - The action inside `data` is `{ header: {...}, data: { type, ... } }`
 *   with field order pinned by `../types/holochain-serialization.ts`
 *   (Task 9) - reused here via its exported `orderedHeader`/`orderedData`
 *   rather than reimplemented, so any upstream `Action` object (whatever
 *   its own JS property insertion order happens to be) always serializes
 *   byte-identically to Rust's derive-generated order.
 * - `OpEntry::Present(entry)` serializes as `{ Present: entry }` (a
 *   newtype-variant map - already `dht-op-types.ts`'s in-memory shape, so
 *   it round-trips unchanged). `OpEntry::Hidden`/`OpEntry::ActionOnly` are
 *   *unit* variants of a plain (no `#[serde]` attributes) Rust enum, and
 *   serde's default externally-tagged representation serializes a unit
 *   variant as a bare string, not a `{ Variant: null }` map - confirmed by
 *   reading `rmp_serde`'s `Serializer::serialize_unit_variant`
 *   (`self.serialize_str(variant)`) at
 *   `crates/holochain_types/src/op.rs`'s `OpEntry` (no serde attributes) and
 *   `rmp-serde` 1.3.0's `encode.rs`. `dht-op-types.ts`'s in-memory
 *   `{ Hidden: null }` / `{ ActionOnly: null }` shape (matching
 *   `@holochain/client`'s `OpEntry` TS type) is therefore converted to the
 *   bare strings `"Hidden"` / `"ActionOnly"` here, at the wire boundary,
 *   rather than changed at the type level.
 */

import { encode } from "@msgpack/msgpack";
import type { Action, SignedAction } from "@holochain/client";

import { ChainOpType } from "./dht-op-types.ts";
import type { ChainOp, OpEntry } from "./dht-op-types.ts";

import { orderedData, orderedHeader } from "../types/holochain-serialization.ts";
import type { SerializableAction } from "../types/holochain-serialization.ts";

/**
 * Re-order an `Action`'s fields into the exact `{ header, data }` shape and
 * key order Rust's `derive(Serialize)` produces, regardless of the JS
 * property insertion order the `Action` object happened to be built with.
 *
 * `action.data`'s cast mirrors the established client-js gap workaround
 * (Task 9): `@holochain/client` 0.21.0's `ActionData` union omits
 * `Create`/`Update`, so `SerializableAction["data"]` (which does cover them)
 * can't be reached without bouncing through `unknown`.
 *
 * Exported for reuse by `../hash/index.ts` (Task 13): the same ordered
 * `Action` encoding is the hashing input for both `ActionHash` and the
 * `ChainOpUniqueForm` a `DhtOpHash` is derived from - see Rust's
 * `ChainOpUniqueForm` (`holochain_types::op`), whose variants all borrow the
 * flat `&Action` unchanged.
 */
export function orderAction(action: Action): Record<string, unknown> {
  return {
    header: orderedHeader({
      author: action.header.author,
      timestamp: action.header.timestamp,
      action_seq: action.header.action_seq,
      prev_action: action.header.prev_action ?? null,
    }),
    data: orderedData(action.data as unknown as SerializableAction["data"]),
  };
}

/** Wire form of a `SignedAction`: `{ data: <ordered action>, signature }`. */
function signedActionToWireForm(signedAction: SignedAction): Record<string, unknown> {
  return {
    data: orderAction(signedAction.data),
    signature: signedAction.signature,
  };
}

/**
 * Wire form of an `OpEntry`: `{ Present: entry }` unchanged, or the bare
 * strings `"Hidden"` / `"ActionOnly"` for the unit variants - see the
 * module-level doc comment for why the unit variants aren't maps.
 */
function opEntryToWireForm(opEntry: OpEntry): unknown {
  if ("Present" in opEntry) {
    return { Present: opEntry.Present };
  }
  if ("Hidden" in opEntry) {
    return "Hidden";
  }
  return "ActionOnly";
}

/**
 * Convert a `ChainOp` to the `{ <VariantName>: <payload> } }` shape nested
 * under the outer `{ ChainOp: ... }` wrapper - see the module doc comment
 * for the single-field-map vs. two-field-array split.
 */
function convertChainOpToWireForm(op: ChainOp): Record<string, unknown> {
  const wireSignedAction = signedActionToWireForm(op.signedAction);

  switch (op.type) {
    case ChainOpType.CreateRecord:
    case ChainOpType.CreateEntry:
    case ChainOpType.UpdateEntry:
    case ChainOpType.UpdateRecord:
      return { [op.type]: [wireSignedAction, opEntryToWireForm(op.opEntry)] };

    case ChainOpType.AgentActivity:
    case ChainOpType.DeleteEntry:
    case ChainOpType.DeleteRecord:
    case ChainOpType.CreateLink:
    case ChainOpType.DeleteLink:
      return { [op.type]: wireSignedAction };

    default: {
      const _exhaustiveCheck: never = op;
      throw new Error(`Unknown ChainOp type: ${(_exhaustiveCheck as ChainOp).type}`);
    }
  }
}

/**
 * Serialize a `ChainOp` to msgpack bytes in `DhtOp` wire format for linker
 * transmission: `{ ChainOp: { <VariantName>: <payload> } }`.
 */
export function serializeOpForLinker(op: ChainOp): Uint8Array {
  const dhtOp = { ChainOp: convertChainOpToWireForm(op) };
  return new Uint8Array(encode(dhtOp));
}
