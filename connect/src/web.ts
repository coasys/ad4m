import { css, html, LitElement } from "lit";
import { customElement, state } from "lit/decorators.js";
import autoBind from "auto-bind";
import { VerificationRequestResult } from "@coasys/ad4m/lib/src/runtime/RuntimeTypes";
import { checkConnection, setLocal, wsUrlToHttpBase } from "./utils";
import Ad4mConnect from "./core";
import { Ad4mLogo, ArrowLeftIcon, CreditIcon } from "./components/icons";
import { fetchHosts } from "./services/hostIndex";
import type { RemoteHost, UserInfo } from "./types";
import type { BrowserProgress, BrowserStatus, BrowserStorage } from "./browserExecutor";
import { readIceServers, writeIceServers, clearIceServers } from "./browserExecutor";

import "./components/views/ConnectionOptions";
import "./components/views/LocalAuthentication";
import "./components/views/RemoteAuthentication";
import "./components/views/CurrentState";
import "./components/views/HostBrowser";
import "./components/views/HostDetail";
import "./components/views/LoggedInDashboard";
import "./components/views/BrowserAgent";
import "./components/views/AdamStatus";

type Views =
  | 'connection-options'
  | 'local-authentication'
  | 'remote-authentication'
  | 'current-state'
  | 'host-browser'
  | 'host-detail'
  | 'logged-in-dashboard'
  | 'browser-agent';

const styles = css`
  @import url('https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;700&display=swap');

  :host {
    font-family: 'DM Sans', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
    --ac-primary-color: #91e3fd;
    --ac-primary-color-light: #acebff;
    --ac-success-color: #5dd27d;
    --ac-danger-color: #f4367f;
    --ac-text-color: #fff;
    --ac-background-color: #191c3fe0;
    --ac-border-color-dark: #91d4fd2b;
    --ac-border-color-light: #91d4fd69;
  }

  * {
    box-sizing: border-box;
  }

  .wrapper {
    position: fixed;
    display: grid;
    place-content: center;
    top: 0;
    left: 0;
    height: 100vh;
    height: 100dvh;
    width: 100vw;
    z-index: 99999;
  }

  .backdrop {
    position: absolute;
    top: 0;
    left: 0;
    height: 100vh;
    height: 100dvh;
    width: 100vw;
    background-color: rgba(0, 0, 0, 0.5);
  }

  .modal {
    z-index: 10;
    background-color: var(--ac-background-color);
    border: 1px solid var(--ac-border-color-dark);
    border-radius: 12px;
    padding: 30px;
    width: calc(100vw - 30px);
    max-width: 480px;
    max-height: calc(100vh - 30px);
    max-height: calc(100dvh - 30px);
    overflow-y: auto;
    backdrop-filter: blur(10px);
    -webkit-backdrop-filter: blur(10px); /* Safari */
    display: flex;
    flex-direction: column;
  }

  /* The connected view brings its own compact header and scrolls inside its panels. */
  .modal.connected {
    padding: 20px;
    overflow: hidden;
  }

  .modal-header {
    position: relative;
    display: flex;
    align-items: center;
    justify-content: center;
    color: var(--ac-primary-color);
    margin: 10px 0 30px 0;
    /* Never squeezed: a shrunk header spills its logo over the content below it. */
    flex: 0 0 auto;
  }

  .modal-header > svg {
    width: 70px;
    height: 70px;
  }

  .modal-header .back-button {
    all: unset;
    display: inline-flex;
    align-items: center;
    gap: 8px;
    cursor: pointer;
    font-size: 16px;
    color: rgba(255, 255, 255, 0.5);
    position: absolute;
    left: 0;
    top: 0;
  }

  .modal-header .back-button svg {
    width: 20px;
    height: 20px;
  }

  .modal-header .back-button:hover {
    color: rgba(255, 255, 255, 0.8);
  }

  .modal-content {
    display: flex;
    flex-direction: column;
    flex: 1 1 auto;
    min-height: 0;
  }

  /* Auto margins centre a short view and start an overflowing one at the top, where the
     modal's scroll reaches it; justify-content: center would spill the top of a long view
     over the header. */
  .modal-body {
    display: flex;
    flex-direction: column;
    gap: 20px;
    margin-block: auto;
  }

  /* The connected view fills the modal and scrolls inside its own panels. */
  .modal.connected .modal-body {
    margin-block: 0;
    flex: 1 1 auto;
    min-height: 0;
  }

  .settings-bar {
    position: fixed;
    bottom: 10px;
    right: 10px;
    display: flex;
    align-items: center;
    gap: 6px;
    z-index: 99999;
  }

  .credit-badge {
    display: flex;
    align-items: center;
    gap: 4px;
    background: var(--ac-background-color);
    backdrop-filter: blur(10px);
    -webkit-backdrop-filter: blur(10px);
    border: 1px solid var(--ac-border-color-dark);
    border-radius: 20px;
    padding: 4px 10px;
    font-size: 12px;
    font-weight: 500;
    color: var(--ac-primary-color);
    white-space: nowrap;
  }

  .credit-badge svg {
    width: 14px;
    height: 14px;
  }

  .credit-badge.low-credit {
    color: var(--ac-danger-color);
    border-color: var(--ac-danger-color);
    animation: pulse-danger 2s ease-in-out infinite;
  }

  .settings-button {
    appearance: none;
    border: none;
    background: transparent;
    padding: 0;
    cursor: pointer;
    color: var(--ac-primary-color);
    width: 34px;
    height: 34px;
  }

  .settings-button.low-credit {
    color: var(--ac-danger-color);
    animation: pulse-danger 2s ease-in-out infinite;
  }

  @keyframes pulse-danger {
    0%, 100% { opacity: 1; }
    50% { opacity: 0.4; }
  }
`;

@customElement("ad4m-connect")
export class Ad4mConnectElement extends LitElement {
  static styles = [styles];

  core: Ad4mConnect;

  // Global state
  @state() modalOpen = false;
  @state() private currentView: Views = "connection-options";

  // Local authentication state
  @state() private verificationError = false;

  // Remote authentication state
  @state() private remoteAuthLoading = false;
  @state() private remoteAuthState: VerificationRequestResult | null = null;
  @state() private emailCodeError = false;
  @state() private passwordError = false;
  @state() private accountCreationError = false;

  // Hosting state
  @state() private hosts: RemoteHost[] = [];
  @state() private hostsLoading = false;
  @state() private hostsError: string | null = null;
  @state() private selectedHost: RemoteHost | null = null;
  @state() private userInfo: UserInfo | null = null;
  @state() private lowCredit = false;
  @state() private requestingPayment = false;
  @state() private paymentError: string | null = null;
  private openedDueToCreditDepletion = false;

  // "Run ADAM in this browser" state
  @state() private browserError = "";
  @state() private browserBusy = false;
  @state() private browserStorage: BrowserStorage | null = null;
  @state() private browserProgress: BrowserProgress | null = null;
  // "ADAM status" panel state
  @state() private adamStatus: BrowserStatus | null = null;
  @state() private adamStatusRefreshing = false;
  private adamStatusQueued = false;
  private adamStatusDelay: ReturnType<typeof setTimeout> | undefined;
  @state() private adamCopyState: "idle" | "busy" | "copied" | "failed" = "idle";
  private adamCopyReset?: ReturnType<typeof setTimeout>;
  /** "Keep this data" in the Advanced tab: 'idle' | 'busy' | 'granted' | 'denied'. */
  @state() private persistState: "idle" | "busy" | "granted" | "denied" = "idle";
  /** Aborts the background retry of the stored session (see `connectWhenReachable`). */
  private storedSessionRetry: AbortController | null = null;

  /** Stop retrying the stored session: it connected, or the user chose another way. */
  private stopStoredSessionRetry() {
    this.storedSessionRetry?.abort();
    this.storedSessionRetry = null;
  }

  disconnectedCallback() {
    // A removed element must not be logged in later by a retry it started.
    this.stopStoredSessionRetry();
    clearTimeout(this.adamStatusDelay);
    super.disconnectedCallback();
  }

  connectedCallback() {
    super.connectedCallback();
    autoBind(this);

    // Set up auth listener before attempting connection
    this.core.addEventListener('authstatechange', (e: any) => {
      if (e.detail !== 'locked') this.stopStoredSessionRetry();
      if (e.detail === 'locked' && this.core.browserTab) {
        // In-tab executor: create or unlock its agent.
        this.currentView = "browser-agent";
        this.modalOpen = true;
      } else if (e.detail === 'unauthenticated') {
        // Token expired or invalid - show connection options
        this.currentView = "connection-options";
        this.modalOpen = true;
      } else if (e.detail === 'authenticated') {
        // Successfully authenticated - switch to dashboard and close modal
        this.currentView = "logged-in-dashboard";
        this.modalOpen = false;
      }
      if (this.core.browserTab) void this.refreshAdamStatus();
      // Trigger re-render to update UI based on new auth state
      this.requestUpdate();
    });

    // In-browser executor: a Worker that did not boot, a leader change, an agent not saved.
    this.core.addEventListener('browserfailed', (e: any) => {
      this.browserError = `The in-browser executor did not start: ${e.detail}`;
      this.currentView = "browser-agent";
      this.modalOpen = true;
      void this.refreshAdamStatus();
    });
    this.core.addEventListener('browserrolechange', () => {
      this.requestUpdate();
      this.refreshBrowserStorage();
      void this.refreshAdamStatus();
    });
    this.core.addEventListener('browserleaderchange', () => void this.refreshAdamStatus());
    this.core.addEventListener('browsersaveerror', () => this.requestUpdate());
    this.core.addEventListener('browserprogress', (e: any) => {
      this.browserProgress = e.detail as BrowserProgress;
      void this.refreshAdamStatus();
    });

    // Hosting events
    this.core.addEventListener('userinfochange', (e: any) => {
      const incoming = e.detail as UserInfo;
      // Preserve locally-set wallet address until server confirms it via polling
      if (this.userInfo?.hotWalletAddress && !incoming.hotWalletAddress) {
        incoming.hotWalletAddress = this.userInfo.hotWalletAddress;
      }
      this.userInfo = incoming;
      this.lowCredit = this.userInfo.remainingCredits <= this.core.lowCreditThreshold;
      this.requestUpdate();
    });

    this.core.addEventListener('creditdepleted', () => {
      this.lowCredit = true;
      if (this.core.connectedHost) {
        // Always record depletion state so .forceOpen can act on it later
        this.openedDueToCreditDepletion = true;
        try { this.core.options.onCreditsDepleted?.(); } catch (e) { console.error('[Ad4m Connect] onCreditsDepleted callback error:', e); }
        // Auto-open the dashboard so the user sees the top-up options
        if (!this.modalOpen) {
          this.currentView = "logged-in-dashboard";
          this.modalOpen = true;
        }
      }
      this.requestUpdate();
    });

    if (this.core.mode === 'browser' && this.core.options.webExecutor !== false) {
      // The user chose this browser before: start the executor again; it asks only for unlock.
      this.startInBrowser();
    } else if (this.core.token) {
      // Try to auto-connect with stored token
      this.core.connect().then(() => this.storedSessionConnected()).catch((error) => {
        // Connection failed - show connection options
        console.error('[Ad4m Connect UI] Auto-connect failed:', error);
        this.currentView = "connection-options";
        this.modalOpen = true;
        // The stored session is still the user's: its node may be restarting or redeploying.
        // Keep trying it behind the options; the modal closes on its own once it answers.
        this.storedSessionRetry = new AbortController();
        void this.core.connectWhenReachable({ signal: this.storedSessionRetry.signal })
          .then((client) => { if (client) this.storedSessionConnected(); });
      });
    } else {
      // No token - show connection options
      this.currentView = "connection-options";
      this.modalOpen = true;
    }
  }

  /** The stored session connected, at load or on a later retry: a hosted node tracks its credits. */
  private storedSessionConnected() {
    if (this.core.connectedHost) {
      this.selectedHost = this.core.connectedHost;
      this.core.startCreditSubscription();
    }
  }

  private async changePort(event: CustomEvent) {
    this.core.port = event.detail.port;
    setLocal("ad4m-port", this.core.port.toString());
    this.requestUpdate();
  }

  private async connectLocalNode() {
    this.stopStoredSessionRetry();
    this.core.leaveBrowser();
    // First, try same-origin (works when Vite dev server proxies /health to executor)
    try {
      const probeRes = await fetch(window.location.origin + '/health', { signal: AbortSignal.timeout(2000) });
      if (!probeRes.ok) throw new Error('probe failed');
      const body = await probeRes.json();
      if (body?.status !== 'ok') throw new Error('not an ad4m executor');
      this.core.url = window.location.origin;
      setLocal("ad4m-url", this.core.url);
      console.log('[Ad4m Connect UI] Using same-origin proxy:', this.core.url);
    } catch {
      // Fall back to direct connection
      const host = window.location.hostname === '127.0.0.1' ? '127.0.0.1' : 'localhost';
      // Unchecked: connect() stores it once /health accepts it.
      this.core.url = `http://${host}:${this.core.port}`;
    }
    
    try {
      await this.core.connect();
      this.currentView = "local-authentication";
    } catch (error) {
      console.error('[Ad4m Connect UI] Local node connection failed:', error);
      this.currentView = "connection-options";
    }
  }

  private async startInBrowser() {
    this.stopStoredSessionRetry();
    this.browserError = "";
    this.browserProgress = this.core.browserProgress;
    this.currentView = "browser-agent";
    this.modalOpen = true;
    try {
      await this.core.connectInBrowser();
    } catch (error) {
      console.error('[Ad4m Connect UI] In-browser executor failed:', error);
      this.browserError = error instanceof Error ? error.message : String(error);
    }
    void this.refreshAdamStatus();
  }

  private async browserPassphrase(create: boolean, passphrase: string) {
    this.browserBusy = true;
    this.browserError = "";
    try {
      const ok = create
        ? await this.core.createBrowserAgent(passphrase)
        : await this.core.unlockBrowserAgent(passphrase);
      if (!ok) this.browserError = create ? "Could not create the agent" : "Wrong passphrase";
      // Created but not saved: keep the agent, and show why in the settings view.
      else if (create && this.core.browserSaveError) await this.openSettings();
    } catch (error) {
      this.browserError = error instanceof Error ? error.message : String(error);
    } finally {
      this.browserBusy = false;
    }
  }

  private async openSettings() {
    this.currentView = this.core.connectedHost ? "logged-in-dashboard" : "current-state";
    this.modalOpen = true;
    this.browserStorage = null;
    this.persistState = "idle";
    await this.refreshBrowserStorage();
    void this.refreshAdamStatus();
  }

  private async refreshBrowserStorage() {
    if (!this.core.browserTab) return;
    try { this.browserStorage = await this.core.browserStorage(); }
    catch (error) { console.error('[Ad4m Connect UI] storage.status failed:', error); }
  }

  /** Re-read what the "ADAM status" panel shows; the Worker's answers are the live state.
   *  A read in flight (or a trailing one already scheduled) coalesces calls: a burst
   *  of boot-progress events becomes one more read, not one per event. */
  private async refreshAdamStatus() {
    if (!this.core.browserTab) return;
    if (this.adamStatusRefreshing || this.adamStatusDelay !== undefined) {
      this.adamStatusQueued = true;
      return;
    }
    this.adamStatusRefreshing = true;
    try {
      this.adamStatus = await this.core.browserStatus();
    } catch (error) {
      console.error('[Ad4m Connect UI] browserStatus failed:', error);
    } finally {
      this.adamStatusRefreshing = false;
      if (this.adamStatusQueued) {
        this.adamStatusQueued = false;
        this.adamStatusDelay = setTimeout(() => {
          this.adamStatusDelay = undefined;
          void this.refreshAdamStatus();
        }, 300);
      }
    }
  }

  /** "Copy diagnostics": the status JSON plus the Worker's log tail go to the clipboard. */
  private async copyAdamDiagnostics() {
    this.adamCopyState = "busy";
    clearTimeout(this.adamCopyReset);
    try {
      await navigator.clipboard.writeText(await this.core.browserDiagnostics());
      this.adamCopyState = "copied";
    } catch (error) {
      console.error('[Ad4m Connect UI] Copying diagnostics failed:', error);
      this.adamCopyState = "failed";
    }
    this.adamCopyReset = setTimeout(() => { this.adamCopyState = "idle"; }, 2500);
  }

  /** "Keep this data": ask the browser not to clear this origin's storage under pressure. */
  private async persistStorage() {
    if (this.persistState === "busy") return;
    this.persistState = "busy";
    const granted = await this.core.persistBrowserStorage();
    this.persistState = granted ? "granted" : "denied";
    await this.refreshBrowserStorage();
    void this.refreshAdamStatus();
  }

  private async verifyLocalAd4mCode(event: CustomEvent) {
    const success = await this.core.verifyLocalAd4mCode(event.detail.code);
    this.verificationError = !success;
    if (success) this.modalOpen = false;
  }

  // --- Hosting handlers ---

  private async browseHosts() {
    this.core.leaveBrowser();
    this.hostsLoading = true;
    this.hostsError = null;
    this.currentView = "host-browser";

    try {
      this.hosts = await fetchHosts(this.core.hostIndexUrl);
    } catch (error) {
      console.error('[Ad4m Connect UI] Failed to fetch hosts:', error);
      this.hostsError = error instanceof Error ? error.message : "Failed to load hosts";
    } finally {
      this.hostsLoading = false;
    }
  }

  private async retryFetchHosts() {
    this.hostsLoading = true;
    this.hostsError = null;

    try {
      this.hosts = await fetchHosts(this.core.hostIndexUrl);
    } catch (error) {
      console.error('[Ad4m Connect UI] Failed to fetch hosts:', error);
      this.hostsError = error instanceof Error ? error.message : "Failed to load hosts";
    } finally {
      this.hostsLoading = false;
    }
  }

  private selectHost(e: CustomEvent) {
    this.selectedHost = e.detail.host as RemoteHost;
    this.currentView = "host-detail";
  }

  private async proceedToAuth(e: CustomEvent) {
    const host = e.detail.host as RemoteHost;
    this.selectedHost = host;

    const candidateUrl = host.url;

    try {
      // Verify HTTP reachability before committing URL
      await checkConnection(wsUrlToHttpBase(candidateUrl));
      console.log('[Ad4m Connect UI] Host connection successful:', host.name);

      // Verify it's an AD4M API
      const prevUrl = this.core.url;
      this.core.url = candidateUrl;
      const isValid = await this.core.isValidAd4mAPI();
      if (!isValid) {
        this.core.url = prevUrl;
        throw new Error("Server is reachable but doesn't appear to be an AD4M executor");
      }

      // Validation passed — persist
      setLocal("ad4m-url", candidateUrl);

      // Navigate to remote authentication
      this.currentView = "remote-authentication";
    } catch (error) {
      console.error('[Ad4m Connect UI] Host connection failed:', error);
      // Go back to host detail with an error — for now just go back to browser
      this.hostsError = error instanceof Error ? error.message : "Connection failed";
      this.currentView = "host-browser";
    }
  }

  private async handleAuthSuccess() {
    // Called after successful remote auth when a host is selected
    if (this.selectedHost) {
      this.core.setConnectedHost(this.selectedHost);
      this.core.startCreditSubscription();
      this.currentView = "logged-in-dashboard";
    } else {
      this.modalOpen = false;
    }
  }

  private async handleRequestTopUp(e: CustomEvent) {
    this.requestingPayment = true;
    this.paymentError = null;

    try {
      const result = await this.core.requestTopUp(e.detail.amountHOT);
      if (!result.success) {
        this.paymentError = "Payment request failed";
      }
    } catch (error) {
      this.paymentError = error instanceof Error ? error.message : "Payment request failed";
    } finally {
      this.requestingPayment = false;
    }
  }

  private async handleSetWalletAddress(e: CustomEvent) {
    try {
      await this.core.ad4mClient!.agent.setHotWalletAddress(e.detail.address);
      if (this.userInfo) {
        this.userInfo = { ...this.userInfo, hotWalletAddress: e.detail.address };
      }
    } catch (error) {
      console.error('[Ad4m Connect] Failed to set wallet address:', error);
    }
  }

  // --- Remote authentication handlers (kept for remote-authentication view) ---

  private async connectRemoteNode(e: CustomEvent) {
    // Legacy direct-URL connection (kept for backward compat if needed)
    this.stopStoredSessionRetry();
    this.core.leaveBrowser();
    this.core.url = e.detail.remoteUrl;

    try {
      await checkConnection(wsUrlToHttpBase(e.detail.remoteUrl));
      const isValidAd4mApi = await this.core.isValidAd4mAPI();
      if (!isValidAd4mApi) throw new Error("Server is reachable but doesn't appear to be an AD4M executor");
      setLocal("ad4m-url", this.core.url);

      this.currentView = "remote-authentication";
    } catch (error) {
      console.error('[Ad4m Connect UI] Remote connection failed:', error);
    }
  }

  private async emailLogin(e: CustomEvent) {
    try {
      this.remoteAuthLoading = true;
      this.remoteAuthState = await this.core.submitEmail(e.detail.email);
    } finally {
      this.remoteAuthLoading = false;
    }
  }

  private async verifyEmailCode(event: CustomEvent) {
    try {
      this.remoteAuthLoading = true;
      const success = await this.core.verifyEmailCode(event.detail.email, event.detail.code);
      this.emailCodeError = !success;
      if (success) await this.handleAuthSuccess();
    } catch (error) {
      this.emailCodeError = true;
    } finally {
      this.remoteAuthLoading = false;
    }
  }

  private async passwordLogin(event: CustomEvent) {
    try {
      this.remoteAuthLoading = true;
      const success = await this.core.loginWithPassword(event.detail.email, event.detail.password);
      this.passwordError = !success;
      if (success) await this.handleAuthSuccess();
    } catch (error) {
      this.passwordError = true;
    } finally {
      this.remoteAuthLoading = false;
    }
  }

  private async createAccount(event: CustomEvent) {
    try {
      this.remoteAuthLoading = true;
      const success = await this.core.createAccount(event.detail.email, event.detail.password);
      this.accountCreationError = !success;
      if (success) await this.handleAuthSuccess();
    } catch (error) {
      this.accountCreationError = true;
    } finally {
      this.remoteAuthLoading = false;
    }
  }

  private async disconnect() {
    await this.core.disconnect();
    window.location.reload();
  }

  /** What the next executor start would use as its ICE servers: the stored "Calls" setting, else the app's `webExecutor.config.iceServers`. Empty when neither sets any — the field shows its placeholder, not `[]`. */
  private get iceServersJson(): string {
    const stored = readIceServers();
    if (stored !== null) return JSON.stringify(stored, null, 2);
    return this.configuredIceServers?.length ? JSON.stringify(this.configuredIceServers, null, 2) : "";
  }

  /** The app's `webExecutor.config.iceServers`, when it sets any. */
  private get configuredIceServers(): unknown[] | undefined {
    const webExecutor = this.core.options.webExecutor;
    const configured = webExecutor
      ? (webExecutor.config as { iceServers?: unknown[] } | undefined)?.iceServers
      : undefined;
    return configured?.length ? configured : undefined;
  }

  /** Which list `iceServersJson` is: the browser's own "Calls" setting, the app's configured list, or nothing. */
  private get iceServersSource(): "override" | "default" | "none" {
    if (readIceServers() !== null) return "override";
    return this.configuredIceServers ? "default" : "none";
  }

  private saveIceServers(event: CustomEvent) {
    writeIceServers(event.detail);
    this.requestUpdate();
  }

  private resetIceServers() {
    clearIceServers();
    this.requestUpdate();
  }

  private get backTarget(): Views | null {
    switch (this.currentView) {
      case "local-authentication": return "connection-options";
      case "host-browser": return "connection-options";
      // Always: while it starts, to create, and to unlock (a forgotten passphrase). Back keeps
      // the agent in the browser's storage; it only stops this tab's executor.
      case "browser-agent": return "connection-options";
      case "host-detail": return "host-browser";
      case "remote-authentication": return this.selectedHost ? "host-detail" : "connection-options";
      default: return null;
    }
  }

  private handleBack() {
    const target = this.backTarget;
    if (target) {
      if (this.currentView === "remote-authentication") {
        this.resetRemoteAuthState();
      }
      if (this.currentView === "browser-agent") {
        this.core.leaveBrowser();
        this.browserError = "";
      }
      this.currentView = target;
    }
  }

  private resetRemoteAuthState() {
    this.remoteAuthState = null;
    this.remoteAuthLoading = false;
    this.emailCodeError = false;
    this.passwordError = false;
    this.accountCreationError = false;
  }

  renderViews() {
    if (this.currentView === "connection-options") {
      return html`
        <connection-options
          .port=${this.core.port}
          .showHosting=${!!this.core.options.hosting}
          @change-port=${this.changePort}
          @connect-local-node=${this.connectLocalNode}
          .showBrowser=${this.core.options.webExecutor !== false}
          @run-in-browser=${this.startInBrowser}
          @browse-hosts=${this.browseHosts}
        ></connection-options>
      `;
    }

    if (this.currentView === "browser-agent") {
      const agent = this.core.browserAgent;
      const phase = !agent ? "starting" : agent.initialized ? "unlock" : "create";
      return html`
        <browser-agent
          .phase=${phase}
          .did=${agent?.did ?? ''}
          .error=${this.browserError}
          .busy=${this.browserBusy}
          .progress=${this.browserProgress}
          @create-agent=${(e: CustomEvent) => this.browserPassphrase(true, e.detail.passphrase)}
          @unlock-agent=${(e: CustomEvent) => this.browserPassphrase(false, e.detail.passphrase)}
          @reset-ice-servers=${this.resetIceServers}
        ></browser-agent>
      `;
    }

    if (this.currentView === "local-authentication") {
      return html`
        <local-authentication 
          .capabilities=${this.core.options.capabilities}
          .appname=${this.core.options.appInfo.name}
          .appiconpath=${this.core.options.appInfo.iconPath}
          .verificationError=${this.verificationError}
          @back=${() => { this.currentView = "connection-options" }}
          @request-capability=${() => this.core.requestCapability(true)}
          @verify-code=${this.verifyLocalAd4mCode}
          @clear-verification-error=${() => { this.verificationError = false; }}
        ></local-authentication>
      `;
    }

    if (this.currentView === "host-browser") {
      return html`
        <host-browser
          .hosts=${this.hosts}
          .loading=${this.hostsLoading}
          .error=${this.hostsError}
          .lastHostId=${this.core.connectedHost?.id ?? null}
          .defaultUrl=${this.core.options.remoteUrl ?? ''}
          @select-host=${this.selectHost}
          @back=${() => { this.currentView = "connection-options" }}
          @retry=${this.retryFetchHosts}
        ></host-browser>
      `;
    }

    if (this.currentView === "host-detail") {
      return html`
        <host-detail
          .host=${this.selectedHost!}
          @proceed-to-auth=${this.proceedToAuth}
          @back=${() => { this.currentView = "host-browser" }}
        ></host-detail>
      `;
    }

    if (this.currentView === "remote-authentication") {
      return html`
        <remote-authentication
          .host=${this.selectedHost}
          .remoteAuthLoading=${this.remoteAuthLoading}
          .remoteAuthState=${this.remoteAuthState}
          .emailCodeError=${this.emailCodeError}
          .passwordError=${this.passwordError}
          .accountCreationError=${this.accountCreationError}
          @back=${() => {
            this.currentView = this.selectedHost ? "host-detail" : "connection-options";
          }}
          @email-login=${this.emailLogin}
          @verify-email-code=${this.verifyEmailCode}
          @password-login=${this.passwordLogin}
          @create-account=${this.createAccount}
          @clear-email-code-error=${() => { this.emailCodeError = false; }}
          @reset-auth-state=${() => { this.resetRemoteAuthState(); }}
        ></remote-authentication>
      `;
    }

    if (this.currentView === "logged-in-dashboard") {
      return html`
        <logged-in-dashboard
          .connectedHost=${this.core.connectedHost}
          .userInfo=${this.userInfo}
          .requestingPayment=${this.requestingPayment}
          .paymentError=${this.paymentError}
          .forceOpen=${this.openedDueToCreditDepletion}
          @close=${() => { this.openedDueToCreditDepletion = false; this.modalOpen = false; }}
          @use-app=${() => {
            this.openedDueToCreditDepletion = false;
            try { this.core.options.onUseApp?.(); } catch (e) { console.error('[Ad4m Connect] onUseApp callback error:', e); }
            this.modalOpen = false;
          }}
          @disconnect=${this.disconnect}
          @request-top-up=${this.handleRequestTopUp}
          @set-wallet-address=${this.handleSetWalletAddress}
          @fetch-compute-log=${(e: CustomEvent) => {
            const cb = e?.detail?.callback;
            if (typeof cb !== 'function') return;
            this.core.fetchComputeLog().then(cb).catch((err: any) => {
              console.error('[Ad4m Connect] Failed to fetch compute log:', err);
              cb([]);
            });
          }}
        ></logged-in-dashboard>
      `;
    }

    if (this.currentView === "current-state") {
      return html`
        <current-state
          .url=${this.core.url}
          .port=${this.core.port}
          .authState=${this.core.authState}
          .inBrowser=${!!this.core.browserTab}
          .client=${this.core.ad4mClient}
          .browserStorage=${this.browserStorage}
          .did=${this.core.browserAgent?.did ?? ''}
          .saveError=${this.core.browserSaveError ?? ''}
          .iceServers=${this.iceServersJson}
          .iceServersSource=${this.iceServersSource}
          .adamStatus=${this.adamStatus}
          .adamRefreshing=${this.adamStatusRefreshing}
          .adamCopyState=${this.adamCopyState}
          .persistState=${this.persistState}
          @close=${() => { this.modalOpen = false; }}
          @disconnect=${this.disconnect}
          @save-ice-servers=${this.saveIceServers}
          @reset-ice-servers=${this.resetIceServers}
          @refresh=${this.refreshAdamStatus}
          @copy=${this.copyAdamDiagnostics}
          @takeover=${() => this.core.takeoverBrowserTab()}
          @persist-storage=${this.persistStorage}
        ></current-state>
      `;
    }
  }

  render() {
    if (this.modalOpen) {
      // The connected view brings its own compact header (logo, agent, lock state, Disconnect).
      const connected = this.currentView === "current-state";
      // Show modal
      return html`
        <div class="wrapper">
          <div class="modal ${connected ? 'connected' : ''}">
            ${connected ? '' : html`
              <header class="modal-header">
                ${this.backTarget ? html`
                  <button class="back-button" aria-label="Go back" @click=${this.handleBack}>
                    ${ArrowLeftIcon()} Back
                  </button>
                ` : ''}
                ${Ad4mLogo()}
              </header>
            `}
            <main class="modal-content">
              <div class="modal-body">
                ${this.renderViews()}
                ${!connected && this.core.browserTab ? html`
                  <adam-status
                    .status=${this.adamStatus}
                    .refreshing=${this.adamStatusRefreshing}
                    .recovery=${true}
                    .follower=${this.core.browserTab?.role === "follower"}
                    .copyState=${this.adamCopyState}
                    @refresh=${this.refreshAdamStatus}
                    @copy=${this.copyAdamDiagnostics}
                    @takeover=${() => this.core.takeoverBrowserTab()}
                  ></adam-status>
                ` : ''}
              </div>
            </main>
          </div>
          <div class="backdrop" />
        </div>
      `;
    } else if (this.core.authState === "authenticated") {
      // Show settings button when authenticated and modal is closed
      const credits = this.userInfo?.remainingCredits;
      const showCredits = credits != null && isFinite(credits);
      return html`
        <div class="settings-bar">
          ${showCredits ? html`
            <span class="credit-badge ${this.lowCredit ? 'low-credit' : ''}">
              ${CreditIcon()} ${credits.toFixed(2)} wHOT
            </span>
          ` : ''}
          <button
            type="button"
            class="settings-button ${this.lowCredit ? 'low-credit' : ''}"
            aria-label="Open settings"
            @click=${this.openSettings}
          >
            ${Ad4mLogo()}
          </button>
        </div>
      `;
    }

    // Nothing to render
    return null;
  }
}

export default function Ad4mConnectUI(core: Ad4mConnect): Ad4mConnectElement {
  // Create element and inject the core
  const element = new Ad4mConnectElement();
  element.core = core;
  
  if (core.embedded) {
    // Running in embedded mode - no UI needed
    console.log('[Ad4m Connect] Running in embedded mode - UI will not be shown');
  } else {
    // Not embedded - mount UI to DOM
    console.log('[Ad4m Connect UI] Mounting UI to DOM');
    document.body.appendChild(element);
  }

  return element;
}
