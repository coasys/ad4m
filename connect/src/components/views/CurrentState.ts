import { LitElement, html, css, nothing } from "lit";
import { validateIceServers } from "../../iceServers";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { Ad4mLogo, BrowserIcon, CrossIcon, LocalIcon, RemoteIcon } from "../icons";
import type { Ad4mClient } from "@coasys/ad4m";
import type { AuthStates } from "../../types";
import type { BrowserStatus, BrowserStorage } from "../../browserExecutor";
import { getLocal, setLocal } from "../../utils";
import { maskIceServers, probeIceServers } from "../../iceProbe";
import type { IceProbeOutcome } from "../../iceProbe";
import "./AiSection";
import "./AdamStatus";

/**
 * The connected dialog: a compact header (logo, "Connected", the agent, its lock state,
 * Disconnect) over tabs. Browser mode has all four — Status (the "This Browser" card and the
 * ADAM status panel), AI, Calls (the ICE servers) and Advanced (keeping the browser's data,
 * taking the leader role over, copying diagnostics). A native or remote node runs no in-tab
 * executor, so only Status applies and the dialog shows that one panel without a tab bar.
 *
 * Every panel stays mounted and is hidden while another is active, so the AI tab keeps its
 * scan result and its forms across a tab switch. The tab last used is remembered.
 */

/** The panels of the connected dialog, in the order the tab bar lists them. */
const TABS = [
  { id: "status", label: "Status" },
  { id: "ai", label: "AI" },
  { id: "calls", label: "Calls" },
  { id: "advanced", label: "Advanced" },
] as const;

type TabId = (typeof TABS)[number]["id"];

/** `localStorage` key of the tab last used. */
const TAB_KEY = "ad4m-connect-tab";

/** `did:key:z6Mk…` for the header: the start that says what it is, the tail that tells two agents apart. */
function shortDid(did: string): string {
  return did.length > 26 ? `${did.slice(0, 16)}…${did.slice(-6)}` : did;
}

@customElement("current-state")
export class CurrentState extends LitElement {
  @property({ type: String }) url: string = "";
  @property({ type: Number }) port: number = 12000;
  @property({ type: String }) authState: AuthStates = "unauthenticated";
  /** Set when connected to the in-tab executor ("Run ADAM in this browser"). */
  @property({ type: Boolean }) inBrowser = false;
  /** The connected client — the AI section's `ai.*` calls run on it. */
  @property({ attribute: false }) client: Ad4mClient | null = null;
  @property({ attribute: false }) browserStorage: BrowserStorage | null = null;
  @property({ type: String }) did = "";
  @property({ type: String }) saveError = "";
  /** The ICE servers calls would boot with next, as JSON (the "Calls" setting or the app's default); empty when there are none. */
  @property({ type: String }) iceServers = "";
  /** Which list `iceServers` is: the browser's own "Calls" setting, the app's configured default, or nothing at all. */
  @property({ type: String }) iceServersSource: "override" | "default" | "none" = "none";
  /** What the in-tab executor reports (see `browserStatus()`), for the ADAM status panel. */
  @property({ attribute: false }) adamStatus: BrowserStatus | null = null;
  /** This tab follows another one, read locally from the tab's role (a frozen leader never answers the status call). */
  @property({ type: Boolean }) follower = false;
  /** The error of the last "Save" the page could not store (storage full or blocked). */
  @property({ type: String }) iceSaveError = "";
  /** A status refresh is being answered. */
  @property({ type: Boolean }) adamRefreshing = false;
  /** "Copy diagnostics" feedback: 'idle' | 'busy' | 'copied' | 'failed'. */
  @property({ type: String }) adamCopyState: "idle" | "busy" | "copied" | "failed" = "idle";
  /** "Keep this data" feedback: 'idle' | 'busy' | 'granted' | 'denied'. */
  @property({ type: String }) persistState: "idle" | "busy" | "granted" | "denied" = "idle";

  @state() private activeTab: TabId = (getLocal(TAB_KEY) as TabId | null) ?? "status";
  @state() private iceServersError = "";
  /** The "Test TURN/STUN" run: undefined before the first run, [] while it runs, else its per-URL outcomes. */
  @state() private iceProbeResults: IceProbeOutcome[] | undefined = undefined;
  /** The agent of a native or remote executor, read from the client. */
  @state() private clientDid = "";

  static styles = [
    sharedStyles,
    css`
      :host {
        display: flex;
        flex-direction: column;
        min-height: 0;
      }

      .connected {
        display: flex;
        flex-direction: column;
        gap: 14px;
        flex: 1 1 auto;
        min-height: 0;
      }

      /* Header: logo, "Connected", the agent, its lock state, Disconnect, close. */
      .connected-header {
        display: flex;
        align-items: center;
        gap: 10px;
        flex: 0 0 auto;
      }

      .logo svg {
        display: block;
        width: 30px;
        height: 30px;
        color: var(--ac-primary-color);
      }

      .identity {
        display: flex;
        flex-direction: column;
        gap: 3px;
        flex: 1 1 auto;
        min-width: 0;
      }

      .identity h1 {
        margin: 0;
        font-size: 18px;
        text-align: left;
      }

      .did {
        font-family: monospace;
        font-size: 11px;
        opacity: 0.7;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
      }

      .badge {
        border-radius: 8px;
        padding: 2px 8px;
        font-size: 11px;
        font-weight: 600;
        text-transform: uppercase;
        flex-shrink: 0;
      }

      .badge.authenticated {
        background: rgba(93, 210, 125, 0.2);
        color: var(--ac-success-color);
      }

      .badge.locked {
        background: rgba(255, 193, 7, 0.2);
        color: #ffc107;
      }

      .badge.unauthenticated {
        background: rgba(244, 54, 127, 0.2);
        color: var(--ac-danger-color);
      }

      button.disconnect {
        height: 30px;
        padding: 0 10px;
        font-size: 12px;
        background: transparent;
        color: var(--ac-danger-color);
        border: 1px solid var(--ac-danger-color);
        flex-shrink: 0;
      }

      button.disconnect:hover {
        background: rgba(244, 54, 127, 0.12);
      }

      button.close {
        width: 30px;
        height: 30px;
        padding: 0;
        background: transparent;
        flex-shrink: 0;
      }

      button.close svg {
        width: 18px;
        height: 18px;
        color: rgba(255, 255, 255, 0.6);
      }

      button.close:hover svg {
        color: rgba(255, 255, 255, 0.9);
      }

      /* Tab bar */
      .tablist {
        display: flex;
        gap: 2px;
        flex: 0 0 auto;
        overflow-x: auto;
        border-bottom: 1px solid var(--ac-border-color-dark);
      }

      .tablist button {
        flex: 1 1 auto;
        height: 38px;
        padding: 0 10px;
        font-size: 13px;
        background: transparent;
        color: rgba(255, 255, 255, 0.6);
        border: none;
        border-bottom: 2px solid transparent;
        border-radius: 8px 8px 0 0;
        white-space: nowrap;
      }

      .tablist button:hover {
        color: var(--ac-primary-color-light);
      }

      .tablist button[aria-selected="true"] {
        color: var(--ac-primary-color);
        border-bottom-color: var(--ac-primary-color);
      }

      /* One scroll area per panel: the dialog never grows into a page-long modal. */
      .panels {
        display: flex;
        flex-direction: column;
        flex: 1 1 auto;
        min-height: 0;
      }

      .panel {
        display: flex;
        flex-direction: column;
        gap: 14px;
        flex: 1 1 auto;
        min-height: 0;
        overflow-y: auto;
        padding: 2px;
      }

      .panel[hidden] {
        display: none;
      }

      .panel:focus-visible {
        outline: 2px solid var(--ac-primary-color);
        outline-offset: 2px;
      }

      .box {
        gap: 15px;
      }

      .box-header {
        margin-bottom: 6px;
      }

      .detail-value {
        color: var(--ac-primary-color);
      }

      .did-full {
        font-family: monospace;
        font-size: 11px;
        word-break: break-all;
        text-align: right;
        max-width: 70%;
      }

      .hint {
        font-size: 13px;
        opacity: 0.7;
      }

      .hint.error {
        opacity: 1;
        color: var(--ac-danger-color, #e5484d);
      }

      .hint.ok {
        opacity: 1;
        color: var(--ac-success-color, #5dd27d);
      }

      .auth-status {
        padding: 6px 10px;
        border-radius: 8px;
        font-size: 14px;
        font-weight: 600;
        text-transform: uppercase;
      }

      .auth-status.authenticated {
        background: rgba(93, 210, 125, 0.2);
        color: var(--ac-success-color);
      }

      .auth-status.locked {
        background: rgba(255, 193, 7, 0.2);
        color: #ffc107;
      }

      .auth-status.unauthenticated {
        background: rgba(244, 54, 127, 0.2);
        color: var(--ac-danger-color);
      }

      textarea {
        width: 100%;
        min-height: 80px;
        padding: 10px 12px;
        border-radius: 8px;
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        background: #00091e5c;
        color: #ffffff;
        font-family: monospace;
        font-size: 12px;
        border: none;
        outline: none;
        resize: vertical;
        box-sizing: border-box;
      }

      textarea:focus, textarea:hover {
        box-shadow: 0 0 0 1px var(--ac-primary-color);
      }

      textarea::placeholder {
        color: rgba(255, 255, 255, 0.4);
      }

      /* The effective ICE list, credentials masked. */
      .ice-json {
        margin: 0;
        padding: 10px 12px;
        border-radius: 8px;
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        background: #00091e5c;
        font-family: monospace;
        font-size: 12px;
        white-space: pre-wrap;
        word-break: break-all;
        max-height: 140px;
        overflow-y: auto;
        box-sizing: border-box;
      }

      /* One "Test TURN/STUN" row per probed URL. */
      .ice-result {
        font-size: 12px;
        gap: 8px;
        align-items: baseline;
      }

      .ice-result .url {
        font-family: monospace;
        word-break: break-all;
        flex: 1 1 auto;
      }

      .ice-result .verdict {
        flex-shrink: 0;
        font-weight: 600;
      }

      .ice-result .verdict.ok {
        color: var(--ac-success-color, #5dd27d);
      }

      .ice-result .verdict.fail {
        color: var(--ac-danger-color, #e5484d);
      }

      .ice-result .cause {
        flex-basis: 100%;
        opacity: 0.7;
      }

      .actions {
        display: flex;
        flex-wrap: wrap;
        gap: 8px;
      }

      .actions button {
        flex: 1 1 140px;
        height: 36px;
        padding: 0 12px;
        font-size: 13px;
      }
    `
  ];

  private get connectionType(): 'local' | 'remote' {
    return this.url.includes('localhost') || this.url.includes('127.0.0.1')
      ? 'local'
      : 'remote';
  }

  /** The panels that apply: a native or remote node runs no in-tab executor, so it has Status alone. */
  private get tabs(): readonly { id: TabId; label: string }[] {
    return this.inBrowser ? TABS : TABS.filter((tab) => tab.id === "status");
  }

  /** The active tab, or Status when the remembered one does not apply here. */
  private get activeTabId(): TabId {
    return this.tabs.some((tab) => tab.id === this.activeTab) ? this.activeTab : "status";
  }

  /** The lock state the header badge shows. */
  private get badge(): { label: string; state: string } {
    switch (this.authState) {
      case "authenticated": return { label: "unlocked", state: "authenticated" };
      case "locked": return { label: "locked", state: "locked" };
      default: return { label: "unauthenticated", state: "unauthenticated" };
    }
  }

  /** The connected agent: the in-tab one the core knows, else the node's own. */
  private get agentDid(): string {
    return this.did || this.clientDid;
  }

  updated(changed: Map<string, unknown>) {
    // A native or remote executor's agent is not known to the core: ask the client once.
    if (changed.has("client") && this.client && !this.did) void this.readClientDid();
  }

  private async readClientDid() {
    try {
      const status = await this.client!.agent.status();
      this.clientDid = status?.did ?? "";
    } catch (error) {
      console.error('[Ad4m Connect] Reading the agent status failed:', error);
    }
  }

  private selectTab(id: TabId) {
    this.activeTab = id;
    setLocal(TAB_KEY, id);
  }

  /** Arrow keys, Home and End move along the tab bar and activate the tab they land on. */
  private onTabKeydown(event: KeyboardEvent) {
    const ids = this.tabs.map((tab) => tab.id);
    const index = ids.indexOf(this.activeTabId);
    let next: number;
    switch (event.key) {
      case "ArrowRight":
      case "ArrowDown":
        next = (index + 1) % ids.length;
        break;
      case "ArrowLeft":
      case "ArrowUp":
        next = (index - 1 + ids.length) % ids.length;
        break;
      case "Home":
        next = 0;
        break;
      case "End":
        next = ids.length - 1;
        break;
      default:
        return;
    }
    event.preventDefault();
    const id = ids[next];
    this.selectTab(id);
    void this.updateComplete.then(() => this.renderRoot.querySelector<HTMLElement>(`#tab-${id}`)?.focus());
  }

  private close() {
    this.dispatchEvent(new CustomEvent("close", { bubbles: true, composed: true }));
  }

  private disconnect() {
    this.dispatchEvent(new CustomEvent("disconnect", { bubbles: true, composed: true }));
  }

  private saveIceServers() {
    const text = this.iceServersInput?.value ?? "";
    let servers: unknown;
    try {
      servers = JSON.parse(text || "[]");
    } catch {
      // The engine's message may quote the input, which can hold a credential: say only
      // that it does not parse.
      this.iceServersError = "Invalid JSON: the text is not valid JSON (check brackets, quotes and commas).";
      return;
    }
    const v = validateIceServers(servers);
    if (v.error !== null) {
      this.iceServersError = v.error;
      return;
    }
    this.iceServersError = "";
    this.dispatchEvent(new CustomEvent("save-ice-servers", {
      detail: v.servers, bubbles: true, composed: true,
    }));
  }

  private resetIceServers() {
    this.iceServersError = "";
    this.dispatchEvent(new CustomEvent("reset-ice-servers", { bubbles: true, composed: true }));
  }

  /** "Test TURN/STUN": probe every URL of the effective list and list what each answered. */
  private async runIceProbe() {
    let servers: unknown;
    try {
      servers = JSON.parse(this.iceServers || "[]");
    } catch {
      this.iceServersError = "The configured ICE servers are not valid JSON — fix or reset them first";
      return;
    }
    // The EFFECTIVE list (the app's defaults or the saved setting) goes through the same
    // validator as a save, before any RTCPeerConnection exists: an entry the executor would
    // refuse (an empty secret, a bad URL) shows its error and probes nothing.
    const v = validateIceServers(servers);
    if (v.error !== null) {
      this.iceProbeResults = [];
      this.iceServersError = `The configured ICE servers are invalid — ${v.error}`;
      return;
    }
    this.iceServersError = "";
    this.iceProbeResults = [];
    this.iceProbeResults = await probeIceServers(v.servers);
  }

  private get iceServersInput(): HTMLTextAreaElement | null {
    return this.renderRoot.querySelector<HTMLTextAreaElement>("#ice-servers");
  }

  private emit(name: string) {
    this.dispatchEvent(new CustomEvent(name, { bubbles: true, composed: true }));
  }

  private renderBrowser() {
    const s = this.browserStorage;
    return html`
      <div class="box" data-testid="this-browser">
        <div class="box-header">
          ${BrowserIcon()}
          <h3>This Browser</h3>
        </div>
        ${this.did ? html`
          <div class="row">
            <span>Agent:</span>
            <span class="detail-value did-full">${this.did}</span>
          </div>
        ` : ''}
        ${this.saveError ? html`<p class="hint error" data-testid="save-error">${this.saveError}</p>` : ''}
        <div class="row">
          <span>Storage:</span>
          <span class="detail-value" data-testid="storage-backend">${s?.backend ?? '…'}</span>
        </div>
        <div class="row">
          <span>Persistent:</span>
          <span class="detail-value" data-testid="storage-persistent">${s ? (s.persistent ? 'yes' : 'no') : '…'}</span>
        </div>
        <div class="row">
          <span>This tab:</span>
          <span class="detail-value">${s?.role ?? '…'}</span>
        </div>
        ${s && (s.backend === 'memory' || !s.persistent) ? html`
          <p class="hint">${s.backend === 'memory'
            ? (s.filesSaved
              ? 'Memory-only database: perspectives and links are lost when the page closes. The agent itself is saved separately and stays.'
              : 'Memory only (files: null): the agent and its data are lost when the page closes.')
            : 'The browser may clear this data under storage pressure.'}</p>
        ` : ''}
        <div class="row">
          <span>Status:</span>
          <span class="auth-status ${this.authState}">${this.authState}</span>
        </div>
      </div>
      <!-- The panel's refresh event bubbles up to the dialog, which answers it. -->
      <adam-status
        .status=${this.adamStatus}
        .refreshing=${this.adamRefreshing}
      ></adam-status>
    `;
  }

  private renderNode() {
    const isLocal = this.connectionType === 'local';
    return html`
      <div class="box" data-testid="node">
        <div class="box-header">
          ${isLocal ? LocalIcon() : RemoteIcon()}
          <h3>${isLocal ? 'Local Node' : 'Remote Node'}</h3>
        </div>

        ${isLocal
          ? html`
              <div class="row">
                <span>Port:</span>
                <span class="detail-value">${this.port}</span>
              </div>
              <div class="row">
                <span>URL:</span>
                <span class="detail-value">${this.url}</span>
              </div>
            `
          : html`
              <div class="row">
                <span>URL:</span>
                <span class="detail-value">${this.url}</span>
              </div>
            `
        }

        <div class="row">
          <span>Status:</span>
          <span class="auth-status ${this.authState}">${this.authState}</span>
        </div>
      </div>
    `;
  }

  private renderAi() {
    if (this.authState !== 'authenticated') {
      return html`<p class="hint" data-testid="ai-locked">Unlock your agent to set up AI models.</p>`;
    }
    return html`<ai-section .client=${this.client}></ai-section>`;
  }

  private renderCalls() {
    const source = this.iceServersSource;
    const masked = maskIceServers(this.iceServers);
    const probing = this.iceProbeResults !== undefined && this.iceProbeResults.length === 0;
    return html`
      <div class="box" data-testid="calls">
        <div class="box-header">
          <h3>Calls</h3>
        </div>
        <div class="row">
          <span>ICE servers in effect:</span>
          <span class="detail-value" data-testid="ice-source">${source === "override"
            ? "this browser's setting"
            : source === "default" ? "the app's configured list" : "none"}</span>
        </div>
        ${masked
          ? html`<pre class="ice-json" data-testid="ice-effective">${masked}</pre>`
          : html`<p class="hint" data-testid="ice-empty">No ICE servers are configured — calls fall back to
            a public STUN server (stun.l.google.com:19302), which cannot help when both callers sit
            behind strict NAT. Calls across the internet need a TURN server.</p>`}
        <p class="hint">ICE servers (STUN/TURN) calls go over, as a JSON array
          — <code>[{"urls": ["turn:…"], "username": "…", "credential": "…"}]</code>.
          Overrides the app's defaults; applies at the next start of the in-tab executor.</p>
        <textarea id="ice-servers" data-testid="ice-servers" spellcheck="false"
          aria-label="ICE servers, as a JSON array"
          placeholder='[{"urls": ["turn:…"], "username": "…", "credential": "…"}]'
          .value=${this.iceServers}></textarea>
        ${this.iceSaveError ? html`<p class="hint error" data-testid="ice-save-error">${this.iceSaveError}</p>` : ''}
        ${this.iceServersError ? html`<p class="hint error" data-testid="ice-servers-error">${this.iceServersError}</p>` : ''}
        <div class="row">
          <button class="secondary" @click=${this.saveIceServers}>Save</button>
          <button class="secondary" @click=${this.resetIceServers}>Reset to default</button>
        </div>
        <div class="row">
          <button class="secondary" type="button" data-testid="ice-probe"
            ?disabled=${probing || !masked}
            @click=${this.runIceProbe}>
            ${probing ? "Testing…" : "Test TURN/STUN"}
          </button>
        </div>
        ${this.iceProbeResults?.length ? html`
          ${this.iceProbeResults.map((outcome) => html`
            <div class="row ice-result" data-testid="ice-result">
              <span class="url">${outcome.url}</span>
              <span class="verdict ${outcome.result === "relay" || outcome.result === "srflx" ? "ok" : "fail"}"
                >${outcome.result === "relay" ? "relay ✓" : outcome.result === "srflx" ? "srflx ✓"
                  : outcome.result === "error" ? "error" : "no answer"}</span>
              <span class="cause">${outcome.detail}${outcome.note ? ` (${outcome.note})` : ""}</span>
            </div>`)}
          <p class="hint">relay = TURN answered with an allocation; srflx = STUN mapped this browser.
            A TURN <code>secret</code> entry's credential is minted per call by the executor, so it
            tests without one — a 401 there does not mean calls would fail.</p>
        ` : ''}
      </div>
    `;
  }

  private renderAdvanced() {
    const s = this.browserStorage;
    const follower = this.follower || (!!this.adamStatus && !this.adamStatus.leader);
    return html`
      <div class="box" data-testid="advanced">
        <div class="box-header">
          <h3>Advanced</h3>
        </div>

        <div class="row">
          <span>Storage:</span>
          <span class="detail-value">${s ? `${s.backend}${s.persistent ? ' (persistent)' : ''}` : '…'}</span>
        </div>
        <p class="hint">Ask this browser to keep ADAM's data when it is short of storage. It may
          refuse: a site the person does not use often, or one they never installed, gets cleared.</p>
        <div class="actions">
          <button class="secondary" type="button" data-testid="persist-storage"
            ?disabled=${this.persistState === "busy" || !!s?.persistent}
            @click=${() => this.emit("persist-storage")}>
            ${this.persistState === "busy" ? "Asking…"
              : s?.persistent ? "Data is kept"
              : "Keep this data"}
          </button>
        </div>
        ${this.persistState === "granted" ? html`
          <p class="hint ok" data-testid="persist-granted">This browser keeps ADAM's data.</p>
        ` : this.persistState === "denied" ? html`
          <p class="hint" data-testid="persist-denied">This browser refused — it can still clear the
            data when it is short of storage.</p>
        ` : ''}

        ${follower ? html`
          <p class="hint">Another tab runs ADAM for this origin. This tab can take over when that
            one is frozen or asleep.</p>
          <div class="actions">
            <button class="secondary" type="button" data-testid="adam-takeover"
              @click=${() => this.emit("takeover")}>
              Run ADAM in this tab
            </button>
          </div>
        ` : ''}

        <div class="actions">
          <button class="secondary" type="button" data-testid="adam-copy"
            ?disabled=${this.adamCopyState === "busy"}
            @click=${() => this.emit("copy")}>
            ${this.adamCopyState === "busy" ? "Copying…"
              : this.adamCopyState === "copied" ? "Copied"
              : this.adamCopyState === "failed" ? "Copy failed"
              : "Copy diagnostics"}
          </button>
        </div>
        <p class="hint">Diagnostics are the ADAM status and the executor's last log lines — no keys.</p>
      </div>
    `;
  }

  private renderPanel(id: TabId) {
    switch (id) {
      case "status": return this.inBrowser ? this.renderBrowser() : this.renderNode();
      case "ai": return this.renderAi();
      case "calls": return this.renderCalls();
      case "advanced": return this.renderAdvanced();
    }
  }

  render() {
    const tabs = this.tabs;
    const active = this.activeTabId;
    const badge = this.badge;
    const did = this.agentDid;
    const tabbed = tabs.length > 1;

    return html`
      <div class="connected">
        <header class="connected-header">
          <span class="logo" aria-hidden="true">${Ad4mLogo()}</span>
          <div class="identity">
            <h1>Connected</h1>
            ${did ? html`<span class="did" data-testid="header-did" title=${did}>${shortDid(did)}</span>` : nothing}
          </div>
          <span class="badge ${badge.state}" data-testid="header-badge">${badge.label}</span>
          <button class="disconnect" type="button" data-testid="header-disconnect" @click=${this.disconnect}>
            Disconnect
          </button>
          <button class="close" type="button" aria-label="Close" @click=${this.close}>
            ${CrossIcon()}
          </button>
        </header>

        ${tabbed ? html`
          <div class="tablist" role="tablist" aria-label="Connection settings" @keydown=${this.onTabKeydown}>
            ${tabs.map((tab) => html`
              <button
                type="button"
                role="tab"
                id=${`tab-${tab.id}`}
                data-testid=${`tab-${tab.id}`}
                aria-selected=${tab.id === active ? "true" : "false"}
                aria-controls=${`panel-${tab.id}`}
                tabindex=${tab.id === active ? 0 : -1}
                @click=${() => this.selectTab(tab.id)}
              >${tab.label}</button>
            `)}
          </div>
        ` : nothing}

        <div class="panels">
          ${tabs.map((tab) => html`
            <div
              class="panel"
              id=${`panel-${tab.id}`}
              data-testid=${`panel-${tab.id}`}
              role=${tabbed ? "tabpanel" : nothing}
              aria-labelledby=${tabbed ? `tab-${tab.id}` : nothing}
              tabindex=${tabbed ? 0 : nothing}
              ?hidden=${tab.id !== active}
            >${this.renderPanel(tab.id)}</div>
          `)}
        </div>
      </div>
    `;
  }
}

declare global {
  interface HTMLElementTagNameMap {
    "current-state": CurrentState;
  }
}
