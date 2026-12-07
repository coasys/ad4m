import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { BrowserIcon, CrossIcon, LocalIcon, RemoteIcon } from "../icons";
import type { Ad4mClient } from "@coasys/ad4m";
import type { AuthStates } from "../../types";
import type { BrowserStorage } from "../../browserExecutor";
import "./AiSection";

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
  /** The ICE servers calls would boot with next, as JSON (the "Calls" setting or the app's default). */
  @property({ type: String }) iceServers = "";

  static styles = [
    sharedStyles,
    css`
      .box {
        gap: 15px;
      }

      .box-header {
        margin-bottom: 6px;
      }

      .detail-value {
        color: var(--ac-primary-color);
      }

      .did {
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
    `
  ];

  private get connectionType(): 'local' | 'remote' {
    return this.url.includes('localhost') || this.url.includes('127.0.0.1') 
      ? 'local' 
      : 'remote';
  }

  @state() private iceServersError = "";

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
    } catch (e) {
      this.iceServersError = `Invalid JSON: ${e instanceof Error ? e.message : e}`;
      return;
    }
    if (!Array.isArray(servers)) {
      this.iceServersError = "ICE servers must be a JSON array";
      return;
    }
    this.iceServersError = "";
    this.dispatchEvent(new CustomEvent("save-ice-servers", {
      detail: servers, bubbles: true, composed: true,
    }));
  }

  private resetIceServers() {
    this.iceServersError = "";
    this.dispatchEvent(new CustomEvent("reset-ice-servers", { bubbles: true, composed: true }));
  }

  private get iceServersInput(): HTMLTextAreaElement | null {
    return this.renderRoot.querySelector<HTMLTextAreaElement>("#ice-servers");
  }

  private renderCalls() {
    return html`
      <div class="box">
        <div class="box-header">
          <h3>Calls</h3>
        </div>
        <p class="hint">ICE servers (STUN/TURN) calls go over, as a JSON array
          — <code>[{"urls": ["turn:…"], "username": "…", "credential": "…"}]</code>.
          Overrides the app's defaults; applies at the next start of the in-tab executor.</p>
        <textarea id="ice-servers" data-testid="ice-servers" spellcheck="false"
          .value=${this.iceServers}></textarea>
        ${this.iceServersError ? html`<p class="hint error" data-testid="ice-servers-error">${this.iceServersError}</p>` : ''}
        <div class="row">
          <button class="secondary" @click=${this.saveIceServers}>Save</button>
          <button class="secondary" @click=${this.resetIceServers}>Reset to default</button>
        </div>
      </div>
    `;
  }

  private renderBrowser() {
    const s = this.browserStorage;
    return html`
      <div class="box">
        <div class="box-header">
          ${BrowserIcon()}
          <h3>This Browser</h3>
        </div>
        ${this.did ? html`
          <div class="row">
            <span>Agent:</span>
            <span class="detail-value did">${this.did}</span>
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
      ${this.renderCalls()}
      ${this.authState === 'authenticated' ? html`
        <ai-section .client=${this.client}></ai-section>
      ` : ''}
    `;
  }

  render() {
    if (this.inBrowser) {
      return html`
        <div class="container">
          <div class="close-button" @click=${this.close}>
            ${CrossIcon()}
          </div>
          <div class="header">
            <h1>AD4M Connected</h1>
            <h3>ADAM runs in this browser:</h3>
          </div>
          ${this.renderBrowser()}
          <div class="row center">
            <button class="danger" @click=${this.disconnect}>
              Disconnect
            </button>
          </div>
        </div>
      `;
    }

    const isLocal = this.connectionType === 'local';

    return html`
      <div class="container">
        <div class="close-button" @click=${this.close}>
          ${CrossIcon()}
        </div>

        <div class="header">
          <h1>AD4M Connected</h1>
          <h3>Your current connection details:</h3>
        </div>

        <div class="box">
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

        <div class="row center">
          <button class="danger" @click=${this.disconnect}>
            Disconnect
          </button>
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
