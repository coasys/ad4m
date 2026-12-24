import { CapabilityInput } from '@coasys/ad4m';

export type AppInfo = {
  name: string;
  description: string;
  url: string;
  iconPath?: string;
};

export type Ad4mConnectOptions = {
  appInfo: AppInfo;
  capabilities: CapabilityInput[];
  dataPath?: string;
  port?: number;
  // token?: string;
  url?: string;
  hosting?: boolean;
  mobile?: boolean;
  // Multi-user options
  multiUser?: boolean;
  remoteUrl?: string;
  userEmail?: string;
  userPassword?: string;
  // Security options for embedded mode
  allowedOrigins?: string[];
  // Hosting options
  hostIndexUrl?: string;     // URL of the central host index API
  lowCreditThreshold?: number; // Credits level at which to warn the user (default: 10)
  // Credit lifecycle callbacks
  onCreditsDepleted?: () => void; // Called once when credits reach zero and the modal is opened
  onUseApp?: () => void;          // Called when the user clicks "Use App" after a credit-depletion session
  // "Run ADAM in this browser" (the web executor in this tab); `false` hides the option.
  webExecutor?: WebExecutorOptions | false;
};

/** The in-tab executor (see browserExecutor.ts). Every tab of the app must pass the same. */
export type WebExecutorOptions = {
  /**
   * Where worker.js, web_executor_bg.wasm, brotli_wasm_bg.wasm and ad4m-host-shim.mjs are
   * served, as a directory of them. Unset, Connect resolves them itself from the
   * `@coasys/ad4m-executor` package matching its build. Relative URLs resolve against
   * `document.baseURI`. Same-origin files load as they are: the app's own deploy decides
   * what runs. Cross-origin works too: the page fetches every file (the origin must send
   * `Access-Control-Allow-Origin` for this page), checks each against `integrity` or this
   * build's baked digests, and runs them from blob: URLs.
   */
  assetBaseUrl?: string | URL;
  /**
   * The `sha512-<base64>` digest of each file of a cross-origin `assetBaseUrl` (worker.js,
   * web_executor_bg.wasm, brotli_wasm_bg.wasm, ad4m-host-shim.mjs, mainnet_seed.json), as
   * `digests.json` beside them lists. Unset, the digests baked into this Connect build are
   * used; a build without them refuses a cross-origin or package source.
   */
  integrity?: Record<string, string>;
  /**
   * The executor's one name on this origin (default `ad4m-web`): its Web Lock, BroadcastChannel,
   * IndexedDB file store and OPFS database all derive from it. Two names, two executors.
   */
  name?: string;
  /**
   * Back-compat alias for `name`; must equal `name` when both are given. `null` selects
   * memory-only mode (no OPFS, no IndexedDB).
   */
  files?: string | null;
  /** The core's log level in the Worker. */
  logLevel?: string;
  /**
   * Executor config passed to the core at boot. `iceServers` sets the ICE
   * servers `sfu.getConfig` hands out for calls (`[{urls: [...],
   * username?, credential?}]`, or a relay's shared `secret`); the stored
   * "Calls" setting overrides it (`ad4m-ice-servers` in localStorage).
   */
  config?: object;
  /**
   * URL of the mainnet bootstrap seed JSON to fetch and merge into `config.seed` at boot.
   * Relative URLs resolve against `assetBaseUrl`. Default: `mainnet_seed.json` next to
   * `worker.js` (served by the same build step). Pass `null` to boot without a seed
   * (no language-language, no system languages — `neighbourhood.joinFromUrl` will fail).
   * If the URL is cross-origin the server must send `Access-Control-Allow-Origin: *`.
   * The seed is a trust root (trustedAgents, knownLinkLanguages): a cross-origin seedUrl
   * hands that trust to another host.
   */
  seedUrl?: string | URL | null;
  /** Override the module load (tests, or an app that bundles the executor itself). */
  load?: () => Promise<import('./browserExecutor').WebExecutorModule>;
};

export type ConfigStates = "port" | "url" | "token";
export type AuthStates = "authenticated" | "locked" | "unauthenticated";
export type ConnectionStates = "connecting" | "connected" | "error" | "port-not-found" | "not-connected" | "disconnected" | "checking-local";

/** Host as returned by the central index API */
export type RemoteHost = {
  id: string;
  name: string;
  description?: string;      // host description
  profilePicUrl: string;
  location: string;          // e.g. "Frankfurt, DE"
  url: string;               // API endpoint
  rates: PricingItem[];      // flexible pricing array
  aiModels: string[];        // e.g. ["gpt-4o", "claude-3.5-sonnet"]
  computeSpecs?: string | null; // e.g. "8 vCPU, 32GB RAM"
};

/** Flexible pricing item — avoids locking the interface to a specific pricing model */
export type PricingItem = {
  description: string;       // e.g. "gpt-4o per token", "link write", "SPARQL query"
  priceInHOT: number;        // e.g. 0.000001
};

/** User account data returned by the host after auth */
export type UserInfo = {
  did?: string;
  email?: string;
  remainingCredits: number;  // in wHOT equivalent
  hotWalletAddress: string | null;  // user's wHOT public address (null until set)
  freeAccess: boolean;
};

/** A single compute activity log entry */
export type ComputeLogEntryData = {
  id: number;
  agentDid: string;
  email?: string | null;
  timestamp: string;
  operation: string;
  summary: string | null;
  cost: number;
  creditsAfter: number;
};