import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { CheckIcon, CrossIcon, CreditIcon, MapPinIcon, WalletIcon } from "../icons";
import type { RemoteHost, UserInfo, ComputeLogEntryData } from "../../types";

@customElement("logged-in-dashboard")
export class LoggedInDashboard extends LitElement {
  @property({ type: Object }) connectedHost: RemoteHost | null = null;
  @property({ type: Object }) userInfo: UserInfo | null = null;
  @property({ type: Boolean }) requestingPayment: boolean = false;
  @property({ type: String }) paymentError: string | null = null;
  @property({ type: String }) walletError: string | null = null;
  /** When true (credit-depletion session), the X close button is hidden — the only exits are "Use App" or "Disconnect" */
  @property({ type: Boolean }) forceOpen: boolean = false;

  @state() private walletInput = "";
  @state() private editingWallet = false;
  @state() private codeCopied = false;
  @state() private topUpAmount = "";
  @state() private awaitingApproval = false;
  @state() private creditsUpdated = false;
  @state() private activityLogOpen = false;
  @state() private activityLog: ComputeLogEntryData[] = [];
  @state() private activityLogLoading = false;
  private previousCredits: number | null = null;

  static styles = [
    sharedStyles,
    css`
      .dashboard-header {
        text-align: center;
      }

      .host-badge {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 5px;
        font-size: 14px;
        color: rgba(255, 255, 255, 0.6);
        margin-bottom: 8px;
      }

      .host-badge strong {
        color: #ffffff;
      }

      .host-badge svg {
        opacity: 0.7;
      }

      .credit-display {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 10px;
        padding: 16px;
        border-radius: 8px;
        background: rgba(128, 178, 201, 0.14);
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
      }

      .credit-display svg {
        width: 24px;
        height: 24px;
        color: var(--ac-primary-color);
        flex-shrink: 0;
      }

      .credit-amount {
        font-size: 28px;
        font-weight: 700;
        color: #ffffff;
      }

      .credit-label {
        font-size: 14px;
        color: rgba(255, 255, 255, 0.5);
      }

      .credit-display.depleted {
        background: rgba(244, 54, 127, 0.12);
        box-shadow: 0 0 0 1px var(--ac-danger-color);
      }

      .credit-display.free-access {
        background: rgba(93, 210, 125, 0.14);
        box-shadow: 0 0 0 1px var(--ac-success-color);
      }

      .credit-display.free-access .credit-amount {
        color: var(--ac-success-color);
        font-size: 20px;
      }

      .depleted-banner {
        text-align: center;
        padding: 10px;
        border-radius: 8px;
        background: rgba(244, 54, 127, 0.15);
        color: var(--ac-danger-color);
        font-size: 14px;
        font-weight: 600;
      }

      .wallet-section {
        display: flex;
        flex-direction: column;
        gap: 8px;
      }

      .wallet-section label {
        display: flex;
        align-items: center;
        gap: 6px;
        font-size: 13px;
        color: rgba(255, 255, 255, 0.6);
        text-transform: uppercase;
        letter-spacing: 0.5px;
        font-weight: 600;
      }

      .wallet-section label svg {
        width: 16px;
        height: 16px;
        color: var(--ac-primary-color);
      }

      .wallet-row {
        display: flex;
        gap: 8px;
      }

      .wallet-row input {
        flex: 1;
      }

      .wallet-row button {
        width: auto;
        flex-shrink: 0;
      }

      .wallet-display {
        display: flex;
        align-items: center;
        gap: 8px;
        padding: 0 16px;
        height: 48px;
        border-radius: 8px;
        background: #00091e5c;
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        font-size: 14px;
        color: var(--ac-primary-color-light);
        font-family: monospace;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
        flex: 1;
      }

      .topup-section {
        display: flex;
        flex-direction: column;
        gap: 10px;
      }

      .topup-section label {
        display: flex;
        align-items: center;
        gap: 6px;
        font-size: 13px;
        color: rgba(255, 255, 255, 0.6);
        text-transform: uppercase;
        letter-spacing: 0.5px;
        font-weight: 600;
      }

      .topup-section label svg {
        width: 16px;
        height: 16px;
        color: var(--ac-primary-color);
      }

      .topup-buttons {
        display: flex;
        gap: 8px;
      }

      .topup-buttons button {
        flex: 1;
        font-size: 14px;
        padding: 0 12px;
        height: 42px;
      }

      .pending-message {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 8px;
        text-align: center;
        padding: 10px;
        border-radius: 8px;
        background: rgba(128, 178, 201, 0.14);
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        color: rgba(255, 255, 255, 0.8);
        font-size: 14px;
      }

      .pending-message .spinner {
        width: 16px;
        height: 16px;
        flex-shrink: 0;
      }

      .success-message {
        text-align: center;
        padding: 10px;
        border-radius: 8px;
        background: rgba(93, 210, 125, 0.15);
        color: var(--ac-success-color);
        font-size: 14px;
        font-weight: 600;
      }

      .success-message svg {
        width: 16px;
        height: 16px;
        flex-shrink: 0;
      }

      .pending-wallet {
        display: flex;
        flex-direction: column;
        gap: 10px;
      }

      .pending-wallet p {
        margin: 0;
        font-size: 14px;
        color: rgba(255,255,255,0.6);
        text-align: center;
      }

      .pending-code {
        font-family: monospace;
        letter-spacing: 1px;
      }

      .error-message {
        text-align: center;
        padding: 10px;
        border-radius: 8px;
        background: rgba(244, 54, 127, 0.15);
        color: var(--ac-danger-color);
        font-size: 14px;
      }

      .email-display {
        font-size: 14px;
        color: rgba(255, 255, 255, 0.5);
        text-align: center;
      }

      .footer-actions {
        display: flex;
        justify-content: center;
        gap: 8px;
      }

      button.full {
        width: 100%;
      }

      .activity-log-toggle {
        display: flex;
        align-items: center;
        justify-content: space-between;
        cursor: pointer;
        padding: 10px 12px;
        border-radius: 8px;
        background: rgba(128, 178, 201, 0.08);
        box-shadow: 0 0 0 1px var(--ac-border-color-light);
        font-size: 14px;
        color: rgba(255, 255, 255, 0.7);
        user-select: none;
      }

      .activity-log-toggle:hover {
        background: rgba(128, 178, 201, 0.14);
      }

      .activity-log-toggle .chevron {
        transition: transform 0.2s;
        font-size: 12px;
      }

      .activity-log-toggle .chevron.open {
        transform: rotate(90deg);
      }

      .activity-log-list {
        max-height: 200px;
        overflow-y: auto;
        display: flex;
        flex-direction: column;
        gap: 4px;
      }

      .activity-log-entry {
        display: flex;
        align-items: center;
        justify-content: space-between;
        padding: 6px 10px;
        border-radius: 6px;
        background: rgba(128, 178, 201, 0.06);
        font-size: 13px;
        color: rgba(255, 255, 255, 0.75);
      }

      .activity-log-entry .op-badge {
        display: inline-block;
        padding: 2px 6px;
        border-radius: 4px;
        font-size: 11px;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.03em;
      }

      .activity-log-entry .op-badge.ai_prompt {
        background: rgba(168, 130, 255, 0.2);
        color: #c4a8ff;
      }

      .activity-log-entry .op-badge.ai_transcription {
        background: rgba(168, 130, 255, 0.2);
        color: #c4a8ff;
      }

      .activity-log-entry .op-badge.ai_embed {
        background: rgba(130, 200, 255, 0.2);
        color: #a8d8ff;
      }

      .activity-log-entry .op-badge.link_write {
        background: rgba(255, 200, 100, 0.2);
        color: #ffd080;
      }

      .activity-log-entry .cost {
        font-weight: 600;
        color: #ffffff;
        white-space: nowrap;
      }

      .activity-log-entry .time {
        font-size: 11px;
        color: rgba(255, 255, 255, 0.4);
        white-space: nowrap;
      }

      .activity-log-entry .summary {
        flex: 1;
        margin: 0 8px;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
        color: rgba(255, 255, 255, 0.5);
        font-size: 12px;
      }

      .activity-log-empty {
        text-align: center;
        padding: 12px;
        color: rgba(255, 255, 255, 0.4);
        font-size: 13px;
      }
    `
  ];

  private close() {
    this.dispatchEvent(new CustomEvent("close", { bubbles: true, composed: true }));
  }

  private _useApp() {
    this.dispatchEvent(new CustomEvent("use-app", { bubbles: true, composed: true }));
  }

  private disconnect() {
    this.dispatchEvent(new CustomEvent("disconnect", { bubbles: true, composed: true }));
  }

  private setWalletAddress() {
    const address = this.walletInput.trim();
    if (!address) return;
    this.editingWallet = false;
    this.dispatchEvent(new CustomEvent("set-wallet-address", { detail: { address }, bubbles: true, composed: true }));
  }

  /** A blank address clears the claim and the wallet. */
  private cancelWallet() {
    this.editingWallet = false;
    this.walletInput = "";
    this.dispatchEvent(new CustomEvent("set-wallet-address", { detail: { address: "" }, bubbles: true, composed: true }));
  }

  private async copyCode(code: string) {
    try {
      await navigator.clipboard.writeText(code);
      this.codeCopied = true;
      setTimeout(() => { this.codeCopied = false; }, 2000);
    } catch (error) {
      console.error('[Ad4m Connect] Could not copy the code:', error);
    }
  }

  /** The claim that still waits for its payment: set, and not the proven wallet. */
  private get pendingWallet() {
    const pending = this.userInfo?.pendingHotWallet;
    return pending && pending.address !== this.userInfo?.hotWalletAddress ? pending : null;
  }

  private requestTopUp(amount: number) {
    this.creditsUpdated = false;
    this.dispatchEvent(new CustomEvent("request-top-up", { detail: { amountHOT: amount }, bubbles: true, composed: true }));
  }

  private truncateMiddle(str: string, startChars = 8, endChars = 6): string {
    if (str.length <= startChars + endChars + 3) return str;
    return `${str.slice(0, startChars)}…${str.slice(-endChars)}`;
  }

  private async toggleActivityLog() {
    this.activityLogOpen = !this.activityLogOpen;
    if (this.activityLogOpen && this.activityLog.length === 0) {
      await this.loadActivityLog();
    }
  }

  private async loadActivityLog() {
    this.activityLogLoading = true;
    try {
      this.dispatchEvent(new CustomEvent('fetch-compute-log', {
        bubbles: true, composed: true,
        detail: {
          callback: (entries: ComputeLogEntryData[]) => {
            this.activityLog = entries;
            this.activityLogLoading = false;
          }
        }
      }));
    } catch {
      this.activityLogLoading = false;
    }
  }

  /** Call this externally to push a realtime log entry */
  pushLogEntry(entry: ComputeLogEntryData) {
    this.activityLog = [entry, ...this.activityLog].slice(0, 100);
  }

  private formatTimeAgo(timestamp: string): string {
    const diff = Date.now() - new Date(timestamp).getTime();
    const seconds = Math.floor(diff / 1000);
    if (seconds < 60) return `${seconds}s ago`;
    const minutes = Math.floor(seconds / 60);
    if (minutes < 60) return `${minutes}m ago`;
    const hours = Math.floor(minutes / 60);
    if (hours < 24) return `${hours}h ago`;
    return `${Math.floor(hours / 24)}d ago`;
  }

  private formatOperation(op: string): string {
    switch (op) {
      case 'ai_prompt': return 'AI Prompt';
      case 'ai_embed': return 'AI Embed';
      case 'ai_transcription': return 'AI Transcription';
      case 'link_write': return 'Link Write';
      default: return op;
    }
  }

  private get hasWallet(): boolean {
    return !!this.userInfo?.hotWalletAddress;
  }

  private get isFreeAccess(): boolean {
    return !!this.userInfo?.freeAccess;
  }

  private get isDepleted(): boolean {
    return this.userInfo != null && !this.userInfo.freeAccess && this.userInfo.remainingCredits <= 0;
  }

  private get topUpDisabled(): boolean {
    return !this.hasWallet || this.requestingPayment || this.awaitingApproval;
  }

  updated(changed: Map<string, unknown>) {
    // When requestingPayment goes from true to false (request sent), enter awaiting approval
    if (changed.has('requestingPayment') && !this.requestingPayment && !this.paymentError) {
      const wasRequesting = changed.get('requestingPayment') as boolean;
      if (wasRequesting) {
        this.awaitingApproval = true;
        this.previousCredits = this.userInfo?.remainingCredits ?? null;
      }
    }
    // Detect credit change while awaiting approval
    if (changed.has('userInfo') && this.awaitingApproval && this.previousCredits !== null) {
      const newCredits = this.userInfo?.remainingCredits ?? 0;
      if (newCredits !== this.previousCredits) {
        this.awaitingApproval = false;
        this.creditsUpdated = true;
        this.previousCredits = null;
        setTimeout(() => { this.creditsUpdated = false; }, 4000);
      }
    }
    // Clear awaiting on error
    if (changed.has('paymentError') && this.paymentError) {
      this.awaitingApproval = false;
      this.previousCredits = null;
    }
    // Initialize wallet input from userInfo
    if (changed.has('userInfo') && this.userInfo?.hotWalletAddress && !this.walletInput) {
      this.walletInput = this.userInfo.hotWalletAddress;
    }
  }

  render() {
    const credits = this.userInfo?.remainingCredits ?? 0;

    return html`
      <div class="container">
        ${this.forceOpen ? '' : html`<div class="close-button" @click=${this.close}>${CrossIcon()}</div>`}

        <div class="dashboard-header">
          <h1>Dashboard</h1>
          ${this.connectedHost ? html`
            <div class="host-badge">
              Connected to <strong>${this.connectedHost.name}</strong>
            </div>
            <div class="host-badge">
              ${MapPinIcon()} ${this.connectedHost.location}
            </div>
          ` : ''}
          ${this.userInfo?.email ? html`
            <p class="email-display">${this.userInfo.email}</p>
          ` : ''}
        </div>

        <!-- Credit balance -->
        ${this.isFreeAccess ? html`
          <div class="credit-display free-access">
            ${CreditIcon()}
            <span class="credit-amount">Free Access</span>
          </div>
        ` : html`
          <div class="credit-display">
            ${CreditIcon()}
            <span class="credit-amount">${credits.toFixed(2)}</span>
            <span class="credit-label">wHOT</span>
          </div>

          ${this.isDepleted ? html`
            <div class="depleted-banner">Credits depleted — top up to continue using this host</div>
          ` : ''}

          ${!this.hasWallet && !this.pendingWallet ? html`
            <p style="font-size:15px;color:rgba(255,255,255,0.5);text-align:center;">
              Set your wallet address to enable top-ups
            </p>
          ` : ''}

          <!-- Wallet address -->
          <div class="wallet-section">
            <label>${WalletIcon()} wHOT Wallet Address</label>
            ${this.hasWallet && !this.editingWallet ? html`
              <div class="wallet-row">
                <div class="wallet-display" title=${this.userInfo!.hotWalletAddress}>${this.truncateMiddle(this.userInfo!.hotWalletAddress || '')}</div>
                <button class="secondary" @click=${() => { this.editingWallet = true; this.walletInput = this.userInfo!.hotWalletAddress || ''; }}>
                  Change
                </button>
              </div>
            ` : this.pendingWallet && !this.editingWallet ? html`
              <div class="pending-wallet">
                <strong>Confirm your wallet</strong>
                <div class="wallet-row">
                  <div class="wallet-display" title=${this.pendingWallet.address}>${this.truncateMiddle(this.pendingWallet.address)}</div>
                  <button class="secondary" @click=${() => { this.editingWallet = true; this.walletInput = this.pendingWallet!.address; }}>Change</button>
                </div>
                <p>Send any amount from this wallet to the host, with this code in the note. Your wallet is linked when the payment arrives.</p>
                <div class="wallet-row">
                  <div class="wallet-display pending-code">${this.pendingWallet.code}</div>
                  <button class="secondary" @click=${() => this.copyCode(this.pendingWallet!.code)}>${this.codeCopied ? 'Copied' : 'Copy code'}</button>
                </div>
                <button class="secondary" @click=${this.cancelWallet}>Cancel</button>
              </div>
            ` : html`
              <div class="wallet-row">
                <input
                  type="text"
                  placeholder="Enter your wHOT wallet address"
                  .value=${this.walletInput}
                  @input=${(e: Event) => { this.walletInput = (e.target as HTMLInputElement).value; }}
                  @keydown=${(e: KeyboardEvent) => { if (e.key === 'Enter') this.setWalletAddress(); }}
                  style="font-size: 14px;"
                />
                <button
                  class="primary"
                  ?disabled=${!this.walletInput.trim()}
                  @click=${this.setWalletAddress}
                >
                  Save
                </button>
              </div>
            `}
            ${this.walletError ? html`<div class="error-message">${this.walletError}</div>` : ''}
          </div>

          <!-- Top-up -->
          <div class="topup-section">
            <label>${CreditIcon()} Top Up Credits</label>
            <div class="wallet-row">
              <input
                type="number"
                min="1"
                placeholder="Amount in wHOT"
                .value=${this.topUpAmount}
                @input=${(e: Event) => { this.topUpAmount = (e.target as HTMLInputElement).value; }}
                @keydown=${(e: KeyboardEvent) => { if (e.key === 'Enter' && this.topUpAmount && Number(this.topUpAmount) > 0) this.requestTopUp(Number(this.topUpAmount)); }}
                style="font-size: 14px;"
              />
              <button
                class="primary"
                ?disabled=${this.topUpDisabled || !this.topUpAmount || Number(this.topUpAmount) <= 0}
                @click=${() => this.requestTopUp(Number(this.topUpAmount))}
              >
                ${this.requestingPayment ? '...' : 'Top up'}
              </button>
            </div>
            <div class="topup-buttons">
              ${[100, 500, 1000].map(amount => html`
                <button
                  class="secondary"
                  ?disabled=${this.topUpDisabled}
                  @click=${() => { this.topUpAmount = String(amount); this.requestTopUp(amount); }}
                >
                  ${amount} wHOT
                </button>
              `)}
            </div>
          </div>

          ${this.awaitingApproval ? html`
            <div class="pending-message">
              <div class="spinner"></div>
              Open Unyt app and approve the transaction
            </div>
          ` : ''}

          ${this.creditsUpdated ? html`
            <div class="success-message" style="display:flex;align-items:center;justify-content:center;gap:6px;">
              ${CheckIcon()} Credits updated!
            </div>
          ` : ''}

          ${this.paymentError ? html`
            <div class="error-message">${this.paymentError}</div>
          ` : ''}
        `}

        <!-- Activity Log -->
        <div class="activity-log-toggle" @click=${this.toggleActivityLog}>
          <span>Activity Log</span>
          <span class="chevron ${this.activityLogOpen ? 'open' : ''}">&#9654;</span>
        </div>
        ${this.activityLogOpen ? html`
          ${this.activityLogLoading ? html`
            <div class="activity-log-empty">Loading...</div>
          ` : this.activityLog.length === 0 ? html`
            <div class="activity-log-empty">No activity yet</div>
          ` : html`
            <div class="activity-log-list">
              ${this.activityLog.map(entry => html`
                <div class="activity-log-entry">
                  <span class="op-badge ${entry.operation}">${this.formatOperation(entry.operation)}</span>
                  <span class="summary" title=${entry.summary || ''}>${entry.summary || ''}</span>
                  <span class="cost">${entry.cost.toFixed(2)}</span>
                  <span class="time">${this.formatTimeAgo(entry.timestamp)}</span>
                </div>
              `)}
            </div>
          `}
        ` : ''}

        <div class="footer-actions">
          <button class="primary" ?disabled=${this.isDepleted && !this.isFreeAccess} @click=${this._useApp}>
            Use app
          </button>
          <button class="danger-secondary" @click=${this.disconnect}>
            Disconnect
          </button>
        </div>
      </div>
    `;
  }
}

declare global {
  interface HTMLElementTagNameMap {
    "logged-in-dashboard": LoggedInDashboard;
  }
}
