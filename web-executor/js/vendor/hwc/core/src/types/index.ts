/**
 * Core Type Definitions
 *
 * Central export point for all Holochain and bundle types.
 * Import from here for consistent access to types across the codebase.
 */

// Re-export everything from holochain-types
export * from './holochain-types.ts';

// Re-export everything from bundle-types
export * from './bundle-types.ts';

// Re-export serialization types and functions (explicitly to avoid conflicts)
// These are used for signing actions - the serialization MUST match Holochain's format exactly
export { // Serialization function
  serializeAction, // Serializable action union type
  type SerializableAction, // Action header (common fields) and per-variant data content types
  // (for building actions)
  type ActionHeaderContent, // Builder functions (ensure correct field ordering)
  buildDnaAction, buildAgentValidationPkgAction, buildInitZomesCompleteAction, buildCreateAction, buildUpdateAction, buildDeleteAction, buildCreateLinkAction, buildDeleteLinkAction, buildAppEntryType } from './holochain-serialization.ts';
export type { SerializableActionOfType, ActionTypeName, DnaDataContent, AgentValidationPkgDataContent, InitZomesCompleteDataContent, CreateDataContent, UpdateDataContent, DeleteDataContent, CreateLinkDataContent, DeleteLinkDataContent } from './holochain-serialization.ts';
