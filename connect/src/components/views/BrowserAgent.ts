import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { BrowserIcon, CrossIcon } from "../icons";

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
    `,
  ];

  private get mismatch() {
    return this.phase === "create" && this.repeat !== "" && this.repeat !== this.passphrase;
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
            <h3>Loading the executor in this browser…</h3>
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
