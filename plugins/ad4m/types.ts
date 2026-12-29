export interface McpResponse {
  jsonrpc: string;
  id: number;
  result?: any;
  error?: { code: number; message: string; data?: any };
}

export interface McpTool {
  name: string;
  description?: string;
  inputSchema?: Record<string, any>;
}

// WakerSubscription comes from core via ./wakerSubscriptionManager (a pure re-export).
export type { WakerSubscription } from "./wakerSubscriptionManager";

export interface PluginConfig {
  mode?: "managed" | "external";
  mcpEndpoint?: string;
  /** Opt in to sending credentials to a non-loopback plaintext http:// mcpEndpoint. */
  allowInsecureHttp?: boolean;
  /** Auth token — JWT in external mode, admin credential in managed mode (internal). */
  token?: string;
  /** File (mode 0600) with the executor's admin credential. Read only by `/ad4m_bot`, when it runs. */
  adminCredentialFile?: string;
  agentPassphrase?: string;
  ad4mBinaryPath?: string;
  wakerEnabled?: boolean;
  executorUrl?: string;
  wakeUrl?: string;
  wakeToken?: string;
  debounceMs?: number;
  /** How long (ms) the executor gets to answer a waker subscribe handshake before the subscription is queued for re-attempt instead of hanging the tool call (default 15000). */
  subscribeTimeoutMs?: number;
  /** RUST_LOG value for the ad4m-executor process (e.g. "holochain=debug,kitsune=trace"). Only applies when the plugin spawns the executor (managed mode). */
  rustLog?: string;
  /** Where to send executor logs: "file" (default) = ~/.ad4m/ad4m.log only, "openclaw" = openclaw logs only, "both" = both. */
  executorLogTarget?: "file" | "openclaw" | "both";
  /** Run Holochain in managed mode (default true). Set false to start the executor with `--run-holochain false` — no P2P/bootstrap egress, for isolated or offline executors that do not need neighbourhood sync. */
  runHolochain?: boolean;
  /** Mark the agent as a bot in its public profile on every start (default true). Managed mode marks the agent it runs; external mode only a token that acts as a user account (`auth_status` says `user`). False leaves the profile as it is, and does not remove an earlier mark. */
  declareBot?: boolean;
}

