/**
 * get_init_properties host function
 *
 * __hc__get_init_properties_1: `fn get_init_properties(()) -> Option<InitProperties>`
 * (holochain_zome_types::zome_io — see holochain crates/holochain/src/core/ribosome/host_fn/get_init_properties.rs)
 *
 * InitProperties is an opaque `SerializedBytes` newtype
 * (`#[serde(transparent)]`) sourced from `RoleSettings::Provisioned.init_properties`
 * at install time. The host only returns `Some(bytes)` while the DNA's `init`
 * callback is executing; every other call context (including a `WasmError`
 * short-circuit inside init) returns `None`. The Rust host fn clears the
 * conductor-persisted value after a *successful* init — that persistence and
 * clear-after-init lifecycle is install/runtime plumbing that lives outside
 * `packages/core` (see Task 15 report for the extension-side wiring note).
 *
 * Input is `()` (unit) — inputPtr/inputLen are ignored, matching the pattern
 * used by other no-argument host fns (dna_info, agent_info).
 */

import type { HostFunctionImpl } from "./base.ts";
import { serializeResult } from "../serialization.ts";

export const getInitProperties: HostFunctionImpl = (context, _inputPtr, _inputLen) => {
  const { callContext, instance } = context;

  const value = callContext.isInitCallback
    ? (callContext.initProperties ?? null)
    : null;

  return serializeResult(instance, value);
};
