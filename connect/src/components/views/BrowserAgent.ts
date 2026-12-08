import { LitElement, html, css, nothing } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import { BrowserIcon, CrossIcon } from "../icons";
import type { BrowserProgress } from "../../browserExecutor";

/** A byte count for the step line: "512 B", "820 KB", "6.1 MB". */
function formatBytes(bytes: number): string {
  if (bytes < 1024) return `${bytes} B`;
  if (bytes < 1024 * 1024) return `${Math.round(bytes / 1024)} KB`;
  return `${(bytes / (1024 * 1024)).toFixed(1)} MB`;
}

/** `index of total` for a counted step — the count when the total is still unknown. */
function countOf(p: BrowserProgress, unit: string): string {
  const index = p.index?.toLocaleString() ?? "?";
  return p.total ? `${index} of ${p.total.toLocaleString()} ${unit}` : `${index} ${unit}`;
}

/**
 * What the boot is doing now, in one line — `null` when there is nothing to say.
 * The step's `index`/`total` joins the line when it counts: download bytes, a
 * perspective's place in the boot, its rows and proofs, a language's place in
 * the seed's plan.
 */
export function bootStepText(p: BrowserProgress): string | null {
  const name = (address: string) =>
    address.length > 14 ? `…${address.slice(-8)}` : address;
  const plan = p.total ? ` (${p.index ?? "?"} of ${p.total})` : "";
  if (p.phase.startsWith("perspective ")) {
    const space = p.phase.slice(12);
    switch (p.status) {
      case "restoring": return `Restoring ${space} — ${countOf(p, "rows")}…`;
      case "verifying": return `Rechecking ${space} signatures — ${countOf(p, "proofs")}…`;
      default: return `Restoring ${space}${plan}…`;
    }
  }
  if (p.phase.startsWith("sync ")) {
    const space = p.phase.slice(5);
    return p.status === "synced" ? `${space} is in sync.` : `Syncing ${space}…`;
  }
  switch (p.phase) {
    case "cache": return "Checking the cached executor…";
    case "download":
      if (p.status === "cached") return "Loading the cached executor…";
      if (p.index != null) {
        return p.total != null
          ? `Downloading the executor — ${formatBytes(p.index)} of ${formatBytes(p.total)}…`
          : `Downloading the executor — ${formatBytes(p.index)}…`;
      }
      return "Downloading the executor…";
    case "verify": return "Verifying the executor…";
    case "worker": return "Starting the executor worker…";
    case "wasm": return "Loading the executor module…";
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
    case "passphrase": return "Waiting for your passphrase…";
    case "done": return null;
    default: return null;
  }
}

/**
 * The bar's ARIA numbers: `now`/`max` when the step's total is known (a
 * determinate fill), `max` alone while it is not — the indeterminate bar
 * carries no `aria-valuenow`.
 */
export function bootStepFill(p: BrowserProgress | null): { now?: number; max: number } {
  if (p?.index != null && p?.total != null && p.total > 0) {
    return { now: Math.min(p.index, p.total), max: p.total };
  }
  return { max: 100 };
}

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

      .boot-bar {
        width: 100%;
        max-width: 420px;
        height: 6px;
        margin: 0 auto;
        border-radius: 3px;
        background: var(--ac-border-color-light);
        overflow: hidden;
      }

      .boot-bar-fill {
        height: 100%;
        border-radius: 3px;
        background: var(--ac-primary-color);
        transition: width 0.2s ease;
      }

      .boot-bar-fill.indeterminate {
        width: 40%;
        animation: boot-bar-slide 1.4s ease-in-out infinite;
      }

      @keyframes boot-bar-slide {
        0% { transform: translateX(-100%); }
        100% { transform: translateX(250%); }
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
    return this.progress && bootStepText(this.progress);
  }

  /**
   * The bar: determinate while the step's count is known, else a sliding
   * indeterminate fill. `aria-valuetext` gives the step's line to assistive tech.
   */
  private get bootBar() {
    const line = this.progressLine ?? "Starting ADAM in this browser…";
    const { now, max } = bootStepFill(this.progress);
    return html`
      <div class="boot-bar" role="progressbar" aria-label="Starting ADAM" aria-valuemin="0"
           aria-valuemax=${max} aria-valuenow=${now ?? nothing} aria-valuetext=${line}>
        <div class="boot-bar-fill ${now === undefined ? "indeterminate" : ""}"
             style=${now === undefined ? nothing : `width:${(now / max) * 100}%`}></div>
      </div>
    `;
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
          ${this.error ? html`<div class="state danger">${CrossIcon()}<p>${this.error}</p></div>
            <div class="row center">
              <button class="secondary" data-testid="reset-ice-servers"
                @click=${() => this.dispatchEvent(new CustomEvent("reset-ice-servers", { bubbles: true, composed: true }))}>
                Reset Calls setting to default
              </button>
            </div>` : this.bootBar}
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
          ${this.progress?.phase && this.progress.phase !== "passphrase" && this.progressLine
            ? html`${this.bootBar}<p class="progress-note">${this.progressLine}</p>`
            : ""}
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
