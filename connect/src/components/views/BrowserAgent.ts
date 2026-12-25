import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { BrowserIcon, CrossIcon } from "../icons";
import type { BrowserProgress } from "../../browserExecutor";

/**
 * "Run ADAM in this browser": starting the in-tab executor, then creating its agent (new
 * passphrase, twice) or unlocking the existing one.
 */
@customElement("browser-agent")
export class BrowserAgent extends LitElement {
  /** `starting`: the executor boots. `create` / `unlock`: what the passphrase is for. */
  @property({ type: String }) phase: "starting" | "create" | "unlock" = "starting";
  @property({ type: String }) did = "";
  @property({ type: String }) error = "";
  @property({ type: Boolean }) busy = false;
  /** The executor's latest boot-progress update, while it has one. */
  @property({ attribute: false }) progress: BrowserProgress | null = null;

  @state() private passphrase = "";
  @state() private repeat = "";

  static styles = [
    sharedStyles,
    css`
      form {
        display: flex;
        flex-direction: column;
        gap: 12px;
      }

      .did {
        font-family: monospace;
        font-size: 12px;
        opacity: 0.7;
        word-break: break-all;
      }

      button {
        width: 100%;
      }

      .progress-note {
        font-size: 12px;
        opacity: 0.6;
        text-align: center;
        word-break: break-word;
      }
    `,
  ];

  private get mismatch() {
    return this.phase === "create" && this.repeat !== "" && this.repeat !== this.passphrase;
  }

  /** What the boot is doing now, in one line — `null` when there is nothing to say. */
  private get progressLine(): string | null {
    const p = this.progress;
    if (!p) return null;
    const name = (address: string) =>
      address.length > 14 ? `…${address.slice(-8)}` : address;
    const plan = p.total ? ` (${p.index ?? "?"} of ${p.total})` : "";
    if (p.phase.startsWith("perspective "))
      return `Restoring ${p.phase.slice(12)}…`;
    switch (p.phase) {
      case "download": return p.status === "cached" ? "Loading the cached executor…" : "Downloading the executor…";
      case "verify": return "Verifying the executor…";
      case "worker": return "Starting the executor worker…";
      case "wasm": return "Loading the executor…";
      case "files": return "Restoring your data…";
      case "storage": return "Opening the database…";
      case "boot": return "Booting the core…";
      case "ready": return "The core is up.";
      case "languages":
        switch (p.status) {
          case "installing": return `Installing a language${p.language ? ` ${name(p.language)}` : ""}${plan}…`;
          case "loaded": {
            const left = p.pending?.length ?? 0;
            return left > 0 ? `Loaded${plan} — ${left} still installing…` : `Languages loaded.`;
          }
          case "failed": return `A language could not be loaded${p.error ? `: ${p.error}` : ""}`;
          default: return "Loading languages…";
        }
      case "done": return null;
      default: return null;
    }
  }

  private submit(e: Event) {
    e.preventDefault();
    if (!this.passphrase || this.busy || this.mismatch) return;
    if (this.phase === "create" && this.repeat !== this.passphrase) return;
    const name = this.phase === "create" ? "create-agent" : "unlock-agent";
    this.dispatchEvent(new CustomEvent(name, { detail: { passphrase: this.passphrase }, bubbles: true, composed: true }));
  }

  render() {
    if (this.phase === "starting") {
      return html`
        <div class="container">
          <div class="header">
            <h1>Starting ADAM</h1>
            <h3>${this.progressLine ?? "Loading the executor in this browser…"}</h3>
          </div>
          ${this.error ? html`<div class="state danger">${CrossIcon()}<p>${this.error}</p></div>` : html`<div class="spinner"></div>`}
        </div>
      `;
    }

    const create = this.phase === "create";
    return html`
      <div class="container">
        <div class="header">
          <h1>${create ? "Create your agent" : "Unlock your agent"}</h1>
          <h3>${create
            ? "ADAM runs in this browser. Your agent's keys stay on this device, locked with a passphrase."
            : "ADAM runs in this browser. Enter your passphrase."}</h3>
        </div>

        <div class="box">
          <div class="box-header">
            ${BrowserIcon()}
            <h3>This Browser</h3>
          </div>
          ${!create && this.did ? html`<p class="did">${this.did}</p>` : ""}
          <form @submit=${this.submit}>
            <input
              type="password"
              name="passphrase"
              placeholder="Passphrase"
              autocomplete=${create ? "new-password" : "current-password"}
              .value=${this.passphrase}
              @input=${(e: Event) => { this.passphrase = (e.target as HTMLInputElement).value; }}
            />
            ${create ? html`
              <input
                type="password"
                name="repeat"
                placeholder="Repeat passphrase"
                autocomplete="new-password"
                .value=${this.repeat}
                @input=${(e: Event) => { this.repeat = (e.target as HTMLInputElement).value; }}
              />
            ` : ""}
            ${this.mismatch ? html`<div class="state danger">${CrossIcon()}<p>The passphrases differ</p></div>` : ""}
            ${this.error ? html`<div class="state danger">${CrossIcon()}<p>${this.error}</p></div>` : ""}
            <button class="primary" type="submit" ?disabled=${this.busy || !this.passphrase || (create && this.repeat !== this.passphrase)}>
              ${this.busy ? (create ? "Creating…" : "Unlocking…") : (create ? "Create agent" : "Unlock")}
            </button>
          </form>
          ${this.progress?.phase === "languages" && this.progressLine
            ? html`<p class="progress-note">${this.progressLine}</p>` : ""}
        </div>
      </div>
    `;
  }
}

declare global {
  interface HTMLElementTagNameMap {
    "browser-agent": BrowserAgent;
  }
}
