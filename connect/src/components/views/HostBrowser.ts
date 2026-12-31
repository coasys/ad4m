import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { wsUrlToHttpBase } from "../../utils";
import type { RemoteHost } from "../../types";

@customElement("host-browser")
export class HostBrowser extends LitElement {
  @property({ type: String }) error: string | null = null;
  @property({ type: String }) defaultUrl: string = "";

  @state() private manualUrl = "";
  @state() private manualUrlError: string | null = null;
  private defaultApplied = false;

  static styles = [
    sharedStyles,
    css`
      :host {
        display: flex;
        flex-direction: column;
        min-height: 0;
        flex: 1 1 auto;
      }

      .container {
        flex: 1 1 auto;
        min-height: 0;
        overflow: hidden;
      }

      .manual-entry {
        display: flex;
        gap: 8px;
        width: 100%;
        padding: 2px;
      }

      .manual-entry input {
        flex: 1;
      }

      .manual-entry button {
        width: auto;
        flex-shrink: 0;
      }

      .trust-notice {
        display: flex;
        gap: 10px;
        padding: 12px 14px;
        border-radius: 8px;
        background: rgba(255, 200, 50, 0.08);
        border: 1px solid rgba(255, 200, 50, 0.25);
        margin-bottom: 12px;
        font-size: 13px;
        line-height: 1.45;
        color: rgba(255, 255, 255, 0.75);
      }

      .trust-notice svg {
        flex-shrink: 0;
        margin-top: 1px;
      }

      .pinned-label {
        font-size: 11px;
        color: var(--ac-primary-color);
        text-transform: uppercase;
        letter-spacing: 0.5px;
        font-weight: 600;
      }
    `
  ];

  willUpdate(changedProps: import("lit").PropertyValues) {
    // Pre-fill manual URL from defaultUrl on first render only
    if (changedProps.has('defaultUrl') && this.defaultUrl && !this.defaultApplied) {
      this.manualUrl = this.defaultUrl;
      this.defaultApplied = true;
    }
  }

  private selectHost(host: RemoteHost) {
    this.dispatchEvent(new CustomEvent("select-host", { detail: { host }, bubbles: true, composed: true }));
  }

  private connectManualUrl() {
    const url = this.manualUrl.trim();
    if (!url) return;

    let parsedUrl: URL;
    try {
      parsedUrl = new URL(url);
    } catch {
      this.manualUrlError = "Invalid URL format";
      return;
    }

    if (!['http:', 'https:', 'ws:', 'wss:'].includes(parsedUrl.protocol)) {
      this.manualUrlError = "URL must use http:// or https:// protocol";
      return;
    }

    this.manualUrlError = null;

    // Normalize legacy ws/wss URLs to http/https
    const normalizedUrl = (parsedUrl.protocol === 'ws:' || parsedUrl.protocol === 'wss:')
      ? wsUrlToHttpBase(url)
      : url;

    const host: RemoteHost = {
      id: `manual-${Date.now()}`,
      name: parsedUrl.hostname,
      profilePicUrl: "",
      location: "Custom URL",
      url: normalizedUrl,
      rates: [],
      aiModels: [],
    };

    this.selectHost(host);
  }

  render() {
    return html`
      <div class="container">
        <div class="header">
          <h1>Remote Node</h1>
          <h3>Enter the URL of a host</h3>
        </div>

        <div class="trust-notice">
          <svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="rgba(255, 200, 50, 0.9)" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
            <path d="M10.29 3.86L1.82 18a2 2 0 0 0 1.71 3h16.94a2 2 0 0 0 1.71-3L13.71 3.86a2 2 0 0 0-3.42 0z"/>
            <line x1="12" y1="9" x2="12" y2="13"/>
            <line x1="12" y1="17" x2="12.01" y2="17"/>
          </svg>
          <span>By connecting to a remote host, you are trusting them to run AD4M on your behalf. Your data will be stored on their machine and they will have access to your agent's operations. Only connect to hosts you trust.</span>
        </div>

        ${this.error ? html`<p class="state danger" style="margin-bottom: 6px; font-size: 13px;">${this.error}</p>` : ''}

        <div class="manual-entry">
          <input
            type="text"
            placeholder="https://your-host.example"
            .value=${this.manualUrl}
            @input=${(e: Event) => { this.manualUrl = (e.target as HTMLInputElement).value; this.manualUrlError = null; }}
            @keydown=${(e: KeyboardEvent) => { if (e.key === 'Enter') this.connectManualUrl(); }}
            style="font-size: 14px;"
          />
          <button
            class="primary"
            ?disabled=${!this.manualUrl.trim()}
            @click=${this.connectManualUrl}
          >
            Connect
          </button>
        </div>
        ${this.manualUrlError ? html`<p class="state danger" style="margin-top: 6px; font-size: 13px;">${this.manualUrlError}</p>` : ''}
      </div>
    `;
  }
}

declare global {
  interface HTMLElementTagNameMap {
    "host-browser": HostBrowser;
  }
}
