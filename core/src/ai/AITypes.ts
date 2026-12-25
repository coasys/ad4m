// The AI contract is generated from the executor's Rust types (core/src/generated/api).
// A model is an upstream model on an endpoint: the endpoint owns the URL, the key and the
// protocol; the model names the endpoint, the id the endpoint knows it by, and its type.
export type { Model } from "../generated/api/Model";
export type { ModelInput } from "../generated/api/ModelInput";
export type { ModelType } from "../generated/api/ModelType";
export type { ModelStatus } from "../generated/api/ModelStatus";
export type { ModelState } from "../generated/api/ModelState";
export type { AiEndpoint } from "../generated/api/AiEndpoint";
export type { AiEndpointInput } from "../generated/api/AiEndpointInput";
export type { AiCapability } from "../generated/api/AiCapability";
export type { EndpointKind } from "../generated/api/EndpointKind";
export type { EndpointHealth } from "../generated/api/EndpointHealth";
export type { EndpointState } from "../generated/api/EndpointState";
export type { DetectedEndpoint } from "../generated/api/DetectedEndpoint";
export type { EndpointScan } from "../generated/api/EndpointScan";
export type { EndpointProbe } from "../generated/api/EndpointProbe";
export type { EndpointProbeState } from "../generated/api/EndpointProbeState";
export type { DiscoveredModel } from "../generated/api/DiscoveredModel";
export type { AiDiscoverModelsParams } from "../generated/api/AiDiscoverModelsParams";
// Local AI (`ai.local*`): the executor's own llama.cpp and nemo-speech runtimes.
export type { LocalAiHardware } from "../generated/api/LocalAiHardware";
export type { LocalAiPlan } from "../generated/api/LocalAiPlan";
export type { LocalAiStatus } from "../generated/api/LocalAiStatus";
export type { LocalAiProgress } from "../generated/api/LocalAiProgress";
export type { LocalAiInstallParams } from "../generated/api/LocalAiInstallParams";
export type { LocalAiRemoveParams } from "../generated/api/LocalAiRemoveParams";
