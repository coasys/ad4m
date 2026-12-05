/**
 * DHT Module
 *
 * Provides types and utilities for DHT operations in the browser extension.
 * This includes generating DhtOps from source chain records for publishing.
 */

// Types
export { // OpBasis type
  type OpBasis, // ChainOpType enum + pinned numeric order
  ChainOpType, CHAIN_OP_TYPE_ORDER, // OpEntry helpers
  type OpEntry, opEntryPresent, opEntryHidden, opEntryActionOnly, // ChainOp types
  type ChainOp, // Action to op types mapping
  actionToOpTypes, opCarriesEntry, opBasis, // Publish tracking
  PublishStatus } from "./dht-op-types.ts";
export type { CreateRecordOp, CreateEntryOp, AgentActivityOp, UpdateEntryOp, UpdateRecordOp, DeleteEntryOp, DeleteRecordOp, CreateLinkOp, DeleteLinkOp, PendingPublish } from "./dht-op-types.ts";

// Op production functions
export { produceOpsFromRecord } from "./produce-ops.ts";

// Publish tracking
export { PublishTracker } from "./publish-tracker.ts";
export type { PublishAttemptResult } from "./publish-tracker.ts";

// Publish service
export { PublishService } from "./publish-service.ts";
export type { PublishServiceOptions } from "./publish-service.ts";

// Publish retry on reconnect
export { retryPublishesAfterReconnect } from "./publish-retry.ts";

// Record conversion utilities
export {
  storedActionToClientAction,
  storedEntryToClientEntry,
  storedEntryToRecordEntry,
  buildRecord,
  buildRecords,
  buildSignedActionHashedArray,
} from "./record-converter.ts";

// Op serialization for linker
export { serializeOpForLinker } from "./op-serialization.ts";

// Validation types
export type { ValidateCallbackResult, UnresolvedDependencies, ChainFilter, LimitConditions } from "./validate-types.ts";

// Validation Op types and construction
export { buildOpFromRecord, recordToOps, pendingRecordToOps, getOpVariant } from "./validation-op.ts";
export type { Op, SignedHashed, CreateRecordData, CreateEntryData, UpdateData, DeleteData, AgentActivityData, CreateLinkData, DeleteLinkData, CreateLinkResolver } from "./validation-op.ts";
