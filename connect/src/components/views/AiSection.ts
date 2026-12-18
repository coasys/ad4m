import { LitElement, html, css } from "lit";
import { customElement, property, state } from "lit/decorators.js";
import { sharedStyles } from "../../styles/shared-styles";
import type {
  Ad4mClient,
  AiCapability,
  AiEndpoint,
  DetectedEndpoint,
  EndpointKind,
  EndpointProbe,
  EndpointScan,
  AIModel,
  ModelType,
} from "@coasys/ad4m";

/**
 * The AI tab of the Connect dialog (browser mode): the executor's model servers —
 * a scan of this machine's usual local ports (`ai.detectEndpoints`) listed first, and a
 * manual OpenAI-compatible entry for transcription and for LLM separately under
 * "Add manually". Everything is
 * registered with the executor (`ai.addEndpoint`/`ai.addModel`/`ai.setDefaultModel`), so
 * it lives in the executor's database — the same place the native executor keeps it.
 *
 * The scan's probes are fetches from this tab's Worker and report per port: a local
 * server that answers but refuses this site's reads (no CORS headers, e.g. Ollama
 * without `OLLAMA_ORIGINS`) comes back `BLOCKED`, with how to let it through.
 */

/** One capability as the model type it serves (what `ai.addModel` asks for). */
const MODEL_TYPE: Record<AiCapability, ModelType> = {
  chat: "LLM",
  embeddings: "EMBEDDING",
  transcription: "TRANSCRIPTION",
  speech: "SPEECH",
};

const TYPES_SHOWN: ModelType[] = ["LLM", "TRANSCRIPTION", "EMBEDDING", "SPEECH"];

/** The endpoint kind a manual entry registers as: its protocol is OpenAI's, and a
 * server entered for audio alone is the audio kind (its listing may 404). */
function kindFor(modelType: ModelType): EndpointKind {
  return modelType === "TRANSCRIPTION" || modelType === "SPEECH"
    ? "OPEN_AI_AUDIO"
    : "OPEN_AI_COMPATIBLE";
}

/** `name` for an endpoint entered by URL: the host it answers on. */
function endpointName(baseUrl: string): string {
  try {
    return new URL(baseUrl).host;
  } catch {
    return baseUrl;
  }
}

/** The port of a probed base URL — two probe hosts on one port are one server. */
function portOf(baseUrl: string): string {
  try {
    return new URL(baseUrl).port;
  } catch {
    return baseUrl;
  }
}

interface ManualForm {
  baseUrl: string;
  apiKey: string;
  model: string;
}

const emptyForm = (): ManualForm => ({ baseUrl: "", apiKey: "", model: "" });

@customElement("ai-section")
export class AiSection extends LitElement {
  /** The connected client: the `ai.*` calls run as the operator on the web executor. */
  @property({ attribute: false }) client: Ad4mClient | null = null;

  @state() private _endpoints: AiEndpoint[] = [];
  @state() private _models: AIModel[] = [];
  @state() private _defaults = new Map<ModelType, AIModel>();
  @state() private _loaded = false;

  @state() private _scanResult: EndpointScan | null = null;
  @state() private _scanning = false;
  @state() private _scanDone = false;

  @state() private _busy: string | null = null;
  @state() private _error = "";
  @state() private _notice = "";

  @state() private _llm: ManualForm = emptyForm();
  @state() private _transcription: ManualForm = emptyForm();
  /** The manual forms are collapsed until "Add manually" is pressed. */
  @state() private _manualOpen = false;

  static styles = [
    sharedStyles,
    css`
      .ai-forms {
        display: flex;
        flex-direction: column;
        gap: 10px;
      }

      .ai-forms[hidden] {
        display: none;
      }

      /* The two manual forms stay out of the way until asked for. */
      .ai-manual-toggle {
        width: 100%;
        height: 36px;
        padding: 0 12px;
        font-size: 13px;
        justify-content: flex-start;
        background: rgba(128, 178, 201, 0.08);
        color: var(--ac-primary-color);
        border: 1px solid var(--ac-border-color-light);
      }

      .ai-manual-toggle::before {
        content: "▸";
        font-size: 11px;
      }

      .ai-manual-toggle[aria-expanded="true"]::before {
        content: "▾";
      }

      .ai-form {
        border: 1px solid var(--ac-border-color, rgba(255, 255, 255, 0.12));
        border-radius: 8px;
        padding: 10px;
        display: flex;
        flex-direction: column;
        gap: 8px;
      }

      .ai-form h4 {
        margin: 0;
        font-size: 14px;
      }

      .detected {
        border: 1px solid var(--ac-border-color, rgba(255, 255, 255, 0.12));
        border-radius: 8px;
        padding: 8px 10px;
        margin-bottom: 8px;
      }

      .detected .models {
        font-size: 12px;
        opacity: 0.75;
        margin-top: 4px;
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

      .mono {
        font-family: monospace;
        font-size: 12px;
      }
    `,
  ];

  firstUpdated() {
    void this._load();
  }

  private async _load() {
    if (!this.client) return;
    try {
      const [endpoints, models, defaults] = await Promise.all([
        this.client.ai.endpoints(),
        this.client.ai.getModels(),
        Promise.all(
          TYPES_SHOWN.map(
            async (type) => [type, await this.client!.ai.getDefaultModel(type)] as const,
          ),
        ),
      ]);
      this._endpoints = endpoints;
      this._models = models;
      this._defaults = new Map(defaults.filter(([, m]) => m) as [ModelType, AIModel][]);
      this._loaded = true;
    } catch (error) {
      this._error = errorText(error);
    }
  }

  private async _scan() {
    if (!this.client || this._scanning) return;
    this._scanning = true;
    this._error = "";
    try {
      this._scanResult = await this.client.ai.detectEndpoints();
      this._scanDone = true;
    } catch (error) {
      this._error = errorText(error);
    } finally {
      this._scanning = false;
    }
  }

  /** The registered endpoint for `baseUrl`/`kind`, making one when none matches. */
  private async _ensureEndpoint(kind: EndpointKind, baseUrl: string, apiKey?: string): Promise<AiEndpoint> {
    const normalized = baseUrl.replace(/\/+$/, "");
    const existing = this._endpoints.find(
      (e) => e.baseUrl.replace(/\/+$/, "") === normalized && e.kind === kind,
    );
    if (existing) {
      if (apiKey) {
        return await this.client!.ai.updateEndpoint(existing.id, {
          name: existing.name,
          kind: existing.kind,
          baseUrl: existing.baseUrl,
          apiKey,
        });
      }
      return existing;
    }
    return await this.client!.ai.addEndpoint({
      name: endpointName(baseUrl),
      kind,
      baseUrl,
      apiKey,
    });
  }

  /** Registers `model` on `endpoint` of `modelType` and makes it the type's default
   * when the type has none. Returns whether it was added (a model with the same
   * remote id and type on this endpoint is skipped). */
  private async _registerModel(
    endpoint: AiEndpoint,
    modelType: ModelType,
    remoteModel: string,
  ): Promise<boolean> {
    const duplicate = this._models.find(
      (m) =>
        m.endpointId === endpoint.id &&
        m.remoteModel === remoteModel &&
        m.modelType === modelType,
    );
    const id = duplicate
      ? duplicate.id
      : await this.client!.ai.addModel({
          name: remoteModel,
          modelType,
          endpointId: endpoint.id,
          remoteModel,
        });
    if (!this._defaults.has(modelType)) {
      await this.client!.ai.setDefaultModel(modelType, id);
      // Remember it: the next model of this type in the same operation must not replace it.
      this._defaults.set(modelType, {
        id,
        name: remoteModel,
        modelType,
        endpointId: endpoint.id,
        remoteModel,
      } as AIModel);
    }
    return !duplicate;
  }

  /** Registers the detected endpoint and every model it lists (per-model type from
   * `ai.discoverModels`'s capabilities). */
  private async _useDetected(detected: DetectedEndpoint) {
    if (!this.client || this._busy) return;
    this._busy = detected.baseUrl;
    this._error = "";
    this._notice = "";
    try {
      const endpoint = await this._ensureEndpoint(detected.kind, detected.baseUrl);
      const discovered = await this.client.ai.discoverModels({
        kind: detected.kind,
        baseUrl: detected.baseUrl,
      });
      let added = 0;
      for (const model of discovered) {
        // Every type the model supports (chat and embeddings for one Ollama model).
        const types = new Set(
          model.capabilities.map((capability) => MODEL_TYPE[capability]).filter(Boolean),
        );
        for (const modelType of types) {
          if (await this._registerModel(endpoint, modelType, model.id)) added++;
        }
      }
      this._notice = added
        ? `Registered ${added} model(s) from ${endpoint.baseUrl}.`
        : `No models to add on ${endpoint.baseUrl} — it lists none.`;
      await this._load();
    } catch (error) {
      this._error = errorText(error);
    } finally {
      this._busy = null;
    }
  }

  private async _addManual(modelType: ModelType, form: ManualForm) {
    if (!this.client || this._busy) return;
    this._busy = modelType;
    this._error = "";
    this._notice = "";
    try {
      const endpoint = await this._ensureEndpoint(
        kindFor(modelType),
        form.baseUrl,
        form.apiKey || undefined,
      );
      await this._registerModel(endpoint, modelType, form.model);
      this._notice = `Registered ${form.model} as a ${modelType === "LLM" ? "LLM" : "transcription"} model.`;
      await this._load();
    } catch (error) {
      this._error = errorText(error);
    } finally {
      this._busy = null;
    }
  }

  /**
   * What the scan's probes saw, per port, besides the servers already listed with a
   * Use button: a CORS-blocked listener gets the line that unblocks it, a dead port
   * says nothing was there. A second probe host on a found port adds no line.
   */
  private _probeReport(scan: EndpointScan) {
    const serverPorts = new Set(scan.endpoints.map((e) => portOf(e.baseUrl)));
    const probes = scan.probes.filter((probe) => !serverPorts.has(portOf(probe.baseUrl)));
    const rows = (state: EndpointProbe["state"], note: unknown) =>
      probes
        .filter((probe) => probe.state === state)
        .map(
          (probe) => html`
            <p class="hint" data-testid="ai-probe" data-state=${state.toLowerCase()}>
              <span class="mono">${endpointName(probe.baseUrl)}</span> — ${note}
            </p>
          `,
        );
    const refused = probes.filter((probe) => probe.state === "REFUSED");
    return html`
      ${rows(
        "BLOCKED",
        html`something is listening, but it blocks this site — let it answer this
          page's origin (<span class="mono">OLLAMA_ORIGINS="*"</span> for Ollama,
          <span class="mono">--cors "*"</span> for speaches) and scan again`,
      )}
      ${rows("ANSWERED", "answers, but is no model server")}
      ${rows("SILENT", "took the connection but never answered")}
      ${refused.length
        ? html`<p class="hint" data-testid="ai-scan-empty">
            Nothing answered on
            <span class="mono">${refused.map((probe) => endpointName(probe.baseUrl)).join(", ")}</span>.
          </p>`
        : ""}
    `;
  }

  private _manualForm(
    label: string,
    modelType: ModelType,
    form: ManualForm,
    set: (form: ManualForm) => void,
    placeholder: string,
  ) {
    const busy = this._busy === modelType;
    return html`
      <form class="ai-form" @submit=${(e: Event) => {
        e.preventDefault();
        void this._addManual(modelType, form);
      }}>
        <h4>${label}</h4>
        <input
          required
          placeholder=${placeholder}
          .value=${form.baseUrl}
          data-testid="ai-${modelType.toLowerCase()}-url"
          @input=${(e: InputEvent) => set({ ...form, baseUrl: (e.target as HTMLInputElement).value })}
        />
        <input
          placeholder="API key (optional — stored here, sent to the configured endpoint)"
          .value=${form.apiKey}
          data-testid="ai-${modelType.toLowerCase()}-key"
          autocomplete="off"
          @input=${(e: InputEvent) => set({ ...form, apiKey: (e.target as HTMLInputElement).value })}
        />
        <input
          required
          placeholder="AIModel id (e.g. gpt-4o-mini, whisper-1)"
          .value=${form.model}
          data-testid="ai-${modelType.toLowerCase()}-model"
          @input=${(e: InputEvent) => set({ ...form, model: (e.target as HTMLInputElement).value })}
        />
        <button class="primary" type="submit" data-testid="ai-${modelType.toLowerCase()}-add"
          ?disabled=${busy || !form.baseUrl || !form.model}>
          ${busy ? "Adding…" : "Add"}
        </button>
      </form>
    `;
  }

  render() {
    const configured = this._models.length > 0;
    return html`
      <div class="box" data-testid="ai-section">
        <div class="box-header">
          <h3>AI</h3>
        </div>

        ${!this._loaded && !this._error ? html`<p class="hint">Loading…</p>` : ""}
        ${configured
          ? TYPES_SHOWN.map((type) => {
              const def = this._defaults.get(type);
              const mine = this._models.filter((m) => m.modelType === type);
              if (!def && !mine.length) return "";
              return html`
                <div class="row">
                  <span>${type === "LLM" ? "LLM" : type.toLowerCase()}:</span>
                  <span class="detail-value" data-testid="ai-default-${type}">
                    ${def ? def.remoteModel : mine.map((m) => m.remoteModel).join(", ")}
                  </span>
                </div>
              `;
            })
          : this._loaded
            ? html`<p class="hint">No models configured — prompts and transcription
                need one.</p>`
            : ""}
        ${this._endpoints.map(
          (endpoint) => html`
            <div class="row" data-testid="ai-endpoint">
              <span class="mono">${endpoint.name}</span>
              <span class="detail-value">${endpoint.health?.state ?? ""}</span>
            </div>
          `,
        )}

        <div class="row">
          <button class="secondary" type="button" data-testid="ai-scan"
            ?disabled=${this._scanning} @click=${this._scan}>
            ${this._scanning ? "Scanning…" : "Scan this device"}
          </button>
        </div>

        ${this._scanResult?.endpoints.map(
          (detected) => html`
            <div class="detected" data-testid="ai-detected">
              <div class="row">
                <span class="mono">${detected.baseUrl}</span>
                <button class="secondary" type="button"
                  ?disabled=${this._busy === detected.baseUrl}
                  @click=${() => this._useDetected(detected)}>
                  ${this._busy === detected.baseUrl ? "Adding…" : "Use"}
                </button>
              </div>
              <div class="models">
                ${detected.kind} — ${detected.servedModels.length
                  ? detected.servedModels.join(", ")
                  : "no models listed"}
              </div>
            </div>
          `,
        )}
        ${this._scanDone && this._scanResult ? this._probeReport(this._scanResult) : ""}

        ${this._error ? html`<p class="hint error" data-testid="ai-error">${this._error}</p>` : ""}
        ${this._notice ? html`<p class="hint ok" data-testid="ai-notice">${this._notice}</p>` : ""}

        <button
          type="button"
          class="ai-manual-toggle"
          data-testid="ai-manual-toggle"
          aria-expanded=${this._manualOpen ? "true" : "false"}
          aria-controls="ai-manual-forms"
          @click=${() => { this._manualOpen = !this._manualOpen; }}
        >Add manually</button>
        <div id="ai-manual-forms" class="ai-forms" ?hidden=${!this._manualOpen}>
          ${this._manualForm(
            "Transcription",
            "TRANSCRIPTION",
            this._transcription,
            (form) => (this._transcription = form),
            "Base URL (e.g. http://localhost:8000 — speaches/faster-whisper)",
          )}
          ${this._manualForm(
            "LLM",
            "LLM",
            this._llm,
            (form) => (this._llm = form),
            "Base URL (e.g. http://localhost:1234/v1 — LM Studio, or https://api.openai.com)",
          )}
        </div>
      </div>
    `;
  }
}

function errorText(error: unknown): string {
  return String((error as Error)?.message ?? error);
}

declare global {
  interface HTMLElementTagNameMap {
    "ai-section": AiSection;
  }
}
