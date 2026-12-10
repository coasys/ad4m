import { LitElement, html, css } from "lit";
import { customElement, property } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import type { BrowserStatus } from "../../browserExecutor";

/**
 * The "ADAM status" panel of the Connect dialog, for browser mode: what the in-tab
 * executor is doing — while it boots, while it asks to unlock, and in the Status tab of
 * a connected session. `status` is a snapshot; `refresh` asks the parent for a new one.
 * The actions that act on the executor (take over, copy diagnostics) are the connected
 * dialog's Advanced tab; before a connection there is no Advanced tab, so the boot
 * surface sets `recovery` and this panel offers them itself.
 */
@customElement("adam-status")
export class AdamStatus extends LitElement {
  @property({ attribute: false }) status: BrowserStatus | null = null;
  /** A `refresh` is being answered. */
  @property({ type: Boolean }) refreshing = false;
  /** Offer take-over and copy diagnostics here (the boot/unlock/error surface). */
  @property({ type: Boolean }) recovery = false;
  /** This tab's own role says follower. Authoritative for take-over: known locally, never stale, and present before any status snapshot arrives. */
  @property({ type: Boolean }) follower = false;
  /** Copy feedback the parent reports: 'idle' | 'busy' | 'copied' | 'failed'. */
  @property({ type: String }) copyState: "idle" | "busy" | "copied" | "failed" = "idle";

  static styles = [
    sharedStyles,
    css`
      .status-box {
        display: flex;
        flex-direction: column;
        background: rgba(128, 178, 201, 0.14);
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        border-radius: 8px;
        padding: 14px;
        gap: 10px;
        font-size: 13px;
      }

      .status-header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        font-weight: 600;
        color: var(--ac-primary-color);
      }

      .status-header h3 {
        font-size: 14px;
        font-weight: 600;
        color: var(--ac-primary-color);
      }

      .row {
        justify-content: space-between;
        gap: 12px;
      }

      .row .label {
        opacity: 0.65;
        flex-shrink: 0;
      }

      .row .value {
        font-family: monospace;
        font-size: 12px;
        word-break: break-all;
        text-align: right;
        max-width: 75%;
      }

      .list {
        display: flex;
        flex-direction: column;
        gap: 4px;
      }

      .list .item {
        display: flex;
        align-items: center;
        gap: 8px;
        font-family: monospace;
        font-size: 12px;
        word-break: break-all;
      }

      .item .name {
        flex: 1;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
      }

      .badge {
        border-radius: 8px;
        padding: 1px 7px;
        font-size: 11px;
        font-weight: 600;
        text-transform: uppercase;
        flex-shrink: 0;
      }

      .badge.ready, .badge.authenticated, .badge.done {
        background: rgba(93, 210, 125, 0.2);
        color: var(--ac-success-color);
      }

      .badge.loading, .badge.pending, .badge.locked {
        background: rgba(255, 193, 7, 0.2);
        color: #ffc107;
      }

      .badge.failed, .badge.unauthenticated {
        background: rgba(244, 54, 127, 0.2);
        color: var(--ac-danger-color);
      }

      .error-note {
        font-size: 11px;
        color: var(--ac-danger-color);
        word-break: break-all;
      }

      .warn-note {
        font-size: 11px;
        color: #ffc107;
        word-break: break-all;
      }

      .actions {
        display: flex;
        gap: 8px;
      }

      .actions button {
        height: 32px;
        padding: 0 12px;
        font-size: 12px;
      }
    `,
  ];

  private refresh() {
    this.dispatchEvent(new CustomEvent("refresh", { bubbles: true, composed: true }));
  }

  private copy() {
    this.dispatchEvent(new CustomEvent("copy", { bubbles: true, composed: true }));
  }

  private takeover() {
    this.dispatchEvent(new CustomEvent("takeover", { bubbles: true, composed: true }));
  }

  private leaderBuild(): string {
    const info = this.status?.leaderInfo;
    if (!info?.id) return "…";
    if (!info.version && !info.commit) return "unknown build";
    return `v${info.version ?? "?"}${info.commit ? ` (${info.commit})` : ""}`;
  }

  private short(address: string): string {
    return address.length > 14 ? `…${address.slice(-10)}` : address;
  }

  private bytes(n: number): string {
    const units = ["B", "KiB", "MiB", "GiB"];
    let v = n, u = 0;
    while (v >= 1024 && u < units.length - 1) { v /= 1024; u += 1; }
    return `${u === 0 ? v : v.toFixed(1)} ${units[u]}`;
  }

  /** The boot phase in words: `done` is an up executor, the others what it is doing. */
  private phaseLine(phase: string | null): string {
    switch (phase) {
      case null: return "starting";
      case "wasm": return "loading the executor";
      case "files": return "restoring files";
      case "storage": return "opening the database";
      case "boot": return "booting the core";
      case "ready": return "starting languages";
      case "languages": return "loading languages";
      case "done": return "running";
      default: return phase.startsWith("perspective ") ? `restoring ${phase.slice(12)}` : phase;
    }
  }

  render() {
    const s = this.status;
    const agent = s?.agent ?? null;
    const languages = s?.executor?.languages ?? [];
    const perspectives = s?.perspectives ?? [];
    return html`
      <div class="status-box" data-testid="adam-status">
        <div class="status-header">
          <h3>ADAM status</h3>
          <span class="badge ${agent ? (agent.unlocked ? "authenticated" : "locked") : "loading"}">
            ${agent ? (agent.unlocked ? "unlocked" : "locked") : "…"}
          </span>
        </div>

        <div class="row">
          <span class="label">Mode</span>
          <span class="value" data-testid="adam-mode">this browser${s ? (s.leader ? " — leader" : " — follower") : ""}</span>
        </div>
        <div class="row">
          <span class="label">Executor</span>
          <span class="value" data-testid="adam-version">${s?.executor
            ? `v${s.executor.version}${s.executor.commit ? ` (${s.executor.commit})` : ""}`
            : "…"}</span>
        </div>
        ${s && !s.leader ? html`
          <div class="row">
            <span class="label">Leader</span>
            <span class="value" data-testid="adam-leader">${this.leaderBuild()}</span>
          </div>
          ${s.leaderInfo?.unresponsive ? html`
            <div class="warn-note" data-testid="adam-leader-down">
              ADAM's leader tab is not responding — it may be frozen or asleep. This tab can
              take over and run the executor itself.
            </div>
          ` : ""}
          ${s.buildMismatch ? html`
            <div class="warn-note" data-testid="adam-build-mismatch">
              The leader tab runs a different build of ADAM (${this.leaderBuild()}) — reload that tab.
            </div>
          ` : ""}
        ` : ""}
        ${agent?.did ? html`
          <div class="row">
            <span class="label">Agent</span>
            <span class="value" data-testid="adam-did">${agent.did}</span>
          </div>
        ` : ""}
        <div class="row">
          <span class="label">Boot</span>
          <span class="value" data-testid="adam-phase">${this.phaseLine(s?.phase ?? null)}</span>
        </div>

        ${languages.length > 0 ? html`
          <div class="row">
            <span class="label">Languages</span>
            <span class="value">${languages.filter((l) => l.state === "ready").length} / ${languages.length} ready</span>
          </div>
          <div class="list" data-testid="adam-languages">
            ${languages.map((l) => html`
              <div class="item">
                <span class="badge ${l.state}">${l.state}</span>
                <span class="name">${l.name ?? "(unnamed)"} ${this.short(l.address)}</span>
              </div>
              ${l.error ? html`<div class="error-note">${l.error}</div>` : ""}
            `)}
          </div>
        ` : ""}

        ${s?.perspectives && perspectives.length > 0 ? html`
          <div class="row">
            <span class="label">Perspectives</span>
            <span class="value">${perspectives.length}</span>
          </div>
          <div class="list" data-testid="adam-perspectives">
            ${perspectives.map((p) => html`
              <div class="item">
                <span class="name">${p.name ?? this.short(p.uuid)}${p.sharedUrl ? " (neighbourhood)" : ""}</span>
                <span>${p.linkCount === null ? "?" : p.linkCount} links</span>
                <span class="badge ${p.state === "SYNCED" ? "ready" : p.state === "PRIVATE" ? "pending" : "loading"}">${p.state}</span>
              </div>
            `)}
          </div>
        ` : ""}

        <div class="row">
          <span class="label">Storage</span>
          <span class="value" data-testid="adam-storage">${s?.storage
            ? `${s.storage.backend}${s.storage.persistent ? " (persistent)" : ""}${s.storageUsage !== null ? ` — ${this.bytes(s.storageUsage)}` : ""}`
            : "…"}</span>
        </div>

        <div class="actions">
          ${this.recovery && this.follower ? html`
            <button class="secondary" type="button" data-testid="adam-takeover" @click=${this.takeover}>
              Run ADAM in this tab
            </button>
          ` : ""}
          <button class="secondary" type="button" ?disabled=${this.refreshing} @click=${this.refresh}>
            ${this.refreshing ? "…" : "Refresh"}
          </button>
          ${this.recovery ? html`
            <button class="secondary" type="button" data-testid="adam-copy" ?disabled=${this.copyState === "busy"} @click=${this.copy}>
              ${this.copyState === "busy" ? "Copying…"
                : this.copyState === "copied" ? "Copied"
                : this.copyState === "failed" ? "Copy failed"
                : "Copy diagnostics"}
            </button>
          ` : ""}
        </div>
      </div>
    `;
  }
}

declare global {
  interface HTMLElementTagNameMap {
    "adam-status": AdamStatus;
  }
}
