//! Ollama native provider — `POST {base}/api/chat`.
//!
//! Ollama publishes an OpenAI-compatible endpoint at `/v1/chat/completions`,
//! but it silently ignores `options.num_ctx` and hard-caps context at ~16K
//! tokens.  The native `/api/chat` endpoint honours it.  For a prompt that
//! exceeds 16K — WE's schema context alone runs ~75K — the OpenAI-compat
//! path truncates the input without reporting an error, and the model never
//! sees tool definitions.
//!
//! The native endpoint also returns tool-call arguments as parsed objects
//! rather than JSON strings, streams ndjson lines rather than SSE, and uses
//! `GET /api/tags` (not `/v1/models`) for model discovery.
//!
//! ## Tools
//!
//! Ollama has supported native `tools[]` in `/api/chat` since v0.6.  The
//! schema shape matches OpenAI's `function` wrapper, and the response carries
//! `message.tool_calls[].function.{name, arguments}` with `arguments` already
//! parsed.  This provider sets `supports_native_tools` to `true`, so the
//! harness hands tool definitions through as structured data rather than
//! injecting them into the system prompt.

use anyhow::{anyhow, Result};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::Mutex;
use std::time::Duration;
use tokio::sync::mpsc;
use url::Url;

use super::discovery::{guess_capabilities, Discover};
use super::{
    ChatReply, ChatRequest, ChatRole, ChatTurn, ChatUsage, RemoteChat, ToolCall, ToolSpec,
};
use crate::types::{AiCapability, DiscoveredModel, EndpointKind};

/// Default cap: never request more context than this, even if the model
/// advertises a larger window.  131072 tokens covers the WE schema context
/// (~75K) plus conversation history with room to spare.
///
/// This is only the fallback — how much VRAM to spend on KV cache is the
/// Ollama admin's call, so an endpoint can override it via
/// [`Endpoint::max_num_ctx`](crate::types::Endpoint::max_num_ctx).
const DEFAULT_MAX_NUM_CTX: u32 = 131_072;

/// Fallback if `/api/show` cannot determine the model's native window.
/// Matches Ollama's own default, which allocates a KV cache the model
/// can actually serve without VRAM exhaustion on typical hardware.
const FALLBACK_NUM_CTX: u32 = 2_048;

/// Same reasoning as the Anthropic timeout — a long prompt on a local model
/// can take minutes.
const REQUEST_TIMEOUT: Duration = super::http::CHAT_REQUEST_TIMEOUT;

/// The chat client's HTTP client. On native its requests bound at
/// [`REQUEST_TIMEOUT`]; wasm32's fetch backend has no request timeout, so the
/// bound is `send_within`'s at the sends.
fn ollama_http() -> reqwest::Client {
    let builder = reqwest::Client::builder();
    #[cfg(not(target_arch = "wasm32"))]
    let builder = builder.timeout(REQUEST_TIMEOUT);
    builder.build().unwrap_or_default()
}

pub struct OllamaChat {
    http: reqwest::Client,
    /// Base URL with `/api/chat` appended.
    endpoint: String,
    /// Base URL without any path suffix — used for `/api/show`.
    base: String,
    /// Per-model context window cache.  Populated on first use via `/api/show`.
    model_ctx_cache: Mutex<HashMap<String, u32>>,
    /// Whether `/api/show` listed `thinking` among the model's capabilities.
    /// `think: false` is sent only then: some Ollama versions answer 400
    /// "does not support thinking" for a model whose capabilities omit it.
    thinking_cache: Mutex<HashMap<String, bool>>,
    /// Ceiling for `num_ctx`, from the model entry's `max_num_ctx` when the
    /// operator set one, else [`DEFAULT_MAX_NUM_CTX`].
    max_num_ctx: u32,
}

impl OllamaChat {
    /// Build a client for `base_url`.
    ///
    /// Accepts the base URL with or without a trailing slash.  A `/v1` suffix
    /// is stripped — saved URLs from previous configurations may carry the
    /// OpenAI-compat path, and appending `/api/chat` to that would break.
    ///
    /// `max_num_ctx` is the operator's ceiling for the context window; `None`
    /// uses [`DEFAULT_MAX_NUM_CTX`].
    pub fn new(_api_key: &str, base_url: Url, max_num_ctx: Option<u32>) -> Self {
        let trimmed = base_url.as_str().trim_end_matches('/');
        let root = trimmed.strip_suffix("/v1").unwrap_or(trimmed);
        Self {
            http: ollama_http(),
            endpoint: format!("{root}/api/chat"),
            base: root.to_string(),
            model_ctx_cache: Mutex::new(HashMap::new()),
            thinking_cache: Mutex::new(HashMap::new()),
            max_num_ctx: max_num_ctx.unwrap_or(DEFAULT_MAX_NUM_CTX),
        }
    }

    /// Whether `model` lists `thinking` in `/api/show` capabilities. Cached
    /// with the context window. A show that fails is treated as no: sending
    /// `think` to a model that rejects it fails the completion, while omitting
    /// it only leaves the model's own default.
    async fn model_supports_thinking(&self, model: &str) -> bool {
        if let Some(&cached) = self.thinking_cache.lock().unwrap().get(model) {
            return cached;
        }
        // Only a lookup that answered is remembered: a show that failed once
        // (server restarting) must not pin a thinking model to "no thinking".
        match self.query_model_show(model).await.1 {
            Some(supports) => {
                self.thinking_cache
                    .lock()
                    .unwrap()
                    .insert(model.to_string(), supports);
                supports
            }
            None => false,
        }
    }

    /// The `/api/chat` body: `think: false` only for a model whose `/api/show`
    /// lists `thinking`, and `num_predict` only when the caller capped output.
    async fn request_body(&self, request: &ChatRequest, stream: bool) -> ChatRequestBody {
        let num_ctx = self.resolve_num_ctx(&request.model).await;
        let think =
            if request.disable_thinking && self.model_supports_thinking(&request.model).await {
                Some(false)
            } else {
                None
            };
        ChatRequestBody {
            model: request.model.clone(),
            messages: request.messages.iter().map(to_wire_message).collect(),
            tools: request.tools.iter().map(to_wire_tool).collect(),
            stream,
            options: ChatOptions {
                num_ctx,
                num_predict: request.max_output_tokens,
            },
            format: request.json_schema.clone(),
            think,
        }
    }

    /// Determine `num_ctx` for a model by querying `/api/show`.
    ///
    /// Ollama sizes the KV cache from `num_ctx` at model load.  Requesting
    /// 131K on a model whose native window is 4K or 8K causes multi-GB KV
    /// allocations that can exhaust VRAM or force layers to CPU.  Querying
    /// the model's own context length and capping at `self.max_num_ctx`
    /// avoids this: a 4K model gets 4K; a 128K model gets 128K; nothing
    /// exceeds the cap.
    ///
    /// Result is cached per model name for the lifetime of this client.
    async fn resolve_num_ctx(&self, model: &str) -> u32 {
        // Check cache first (lock scope: just the lookup).
        if let Some(&cached) = self.model_ctx_cache.lock().unwrap().get(model) {
            return cached;
        }

        let ctx = self.query_model_ctx(model).await;

        // Cache the result.
        self.model_ctx_cache
            .lock()
            .unwrap()
            .insert(model.to_string(), ctx);
        ctx
    }

    /// The `num_ctx` requests go out at when `/api/show` cannot be read:
    /// [`FALLBACK_NUM_CTX`], still capped at the operator's `max_num_ctx`.
    /// `context_window_fallback_tokens` answers the same value, so a
    /// budget sized after a failed probe matches the request that follows.
    fn fallback_num_ctx(&self) -> u32 {
        FALLBACK_NUM_CTX.min(self.max_num_ctx)
    }

    /// Query `/api/show` for a model's context length.
    ///
    /// The Modelfile's `num_ctx` (in `parameters`) when the tag sets one,
    /// held to the `<arch>.context_length` in `model_info`; else that
    /// `context_length`.  Falls back to `FALLBACK_NUM_CTX` on any error — the
    /// request still goes out, just with a conservative window.  Every path is capped at
    /// `self.max_num_ctx`, including the fallback, so an operator's ceiling
    /// is never exceeded.
    async fn query_model_ctx(&self, model: &str) -> u32 {
        let fallback = self.fallback_num_ctx();
        self.query_model_show(model).await.0.unwrap_or(fallback)
    }

    /// One `/api/show`: the model's context window (capped at `max_num_ctx`)
    /// and whether its capabilities include `thinking`. `None` for the window
    /// means the caller should use its fallback — a failed show, or a show
    /// that names no context length. `None` for thinking means the show
    /// failed (nothing is known); `Some(false)` is an answer.
    async fn query_model_show(&self, model: &str) -> (Option<u32>, Option<bool>) {
        let url = format!("{}/api/show", self.base);
        let response = match super::http::send_within(
            self.http
                .post(&url)
                .json(&serde_json::json!({ "model": model })),
            &url,
            "",
            REQUEST_TIMEOUT,
        )
        .await
        {
            Ok(r) if r.status().is_success() => r,
            Ok(r) => {
                log::warn!(
                    "Ollama /api/show returned {} for {model}; context window unknown",
                    r.status()
                );
                return (None, None);
            }
            Err(e) => {
                log::warn!(
                    "Could not query Ollama /api/show for {model}: {e}; context window unknown"
                );
                return (None, None);
            }
        };

        let json: serde_json::Value = match super::http::read_json(response).await {
            Ok(v) => v,
            Err(e) => {
                log::warn!("Could not parse /api/show response for {model}: {e}");
                return (None, None);
            }
        };

        let thinking = json
            .get("capabilities")
            .and_then(|v| v.as_array())
            .is_some_and(|caps| caps.iter().any(|c| c.as_str() == Some("thinking")));

        // model_info contains architecture-specific keys like
        // "qwen3.context_length", "llama.context_length", etc.: the base
        // model's trained window.
        let context_length = json
            .get("model_info")
            .and_then(|v| v.as_object())
            .and_then(|info| {
                info.iter()
                    .find(|(key, _)| key.ends_with(".context_length"))
                    .and_then(|(_, val)| val.as_u64())
            });

        // A tag made from a Modelfile (`PARAMETER num_ctx 49152`) lists its
        // own window in `parameters`. It is the window the tag is meant to
        // run at, and the one Ollama loads it at for a request without
        // `num_ctx`. `model_info` keeps the base model's window, often far
        // larger: sending that instead reloads the model with a bigger KV
        // cache. So the Modelfile's value wins, held to the trained window.
        let modelfile_num_ctx =
            json.get("parameters")
                .and_then(|v| v.as_str())
                .and_then(|params| {
                    params.lines().find_map(|line| {
                        let mut parts = line.split_whitespace();
                        match (parts.next(), parts.next()) {
                            // A zero window is no window: fall back to the trained one.
                            (Some("num_ctx"), Some(value)) => {
                                value.parse::<u64>().ok().filter(|&n| n > 0)
                            }
                            _ => None,
                        }
                    })
                });

        let window = match (modelfile_num_ctx, context_length) {
            (Some(tag), Some(trained)) => Some(tag.min(trained)),
            (tag, trained) => tag.or(trained),
        };
        let Some(window) = window else {
            log::warn!("Could not determine context_length for {model}");
            return (None, Some(thinking));
        };
        // Clamp before narrowing: `window as u32` wraps a value above
        // u32::MAX to a tiny window.
        let capped = window.min(u64::from(self.max_num_ctx)) as u32;
        log::info!(
            "Ollama model {model}: context_length={context_length:?}, Modelfile \
             num_ctx={modelfile_num_ctx:?}, using num_ctx={capped}"
        );
        (Some(capped), Some(thinking))
    }
}

/// The Ollama root: the base URL without a trailing slash or an OpenAI-compat `/v1`.
pub(super) fn ollama_root(base_url: &Url) -> String {
    let trimmed = base_url.as_str().trim_end_matches('/');
    trimmed.strip_suffix("/v1").unwrap_or(trimmed).to_string()
}

/// Which models are pulled — `GET {base}/api/tags` — and what each does, from
/// `POST /api/show`. No auth: Ollama runs without credentials.
pub struct OllamaDiscover {
    http: Result<reqwest::Client, String>,
    /// The client's bound, kept for `fetch_json`'s send wrap on wasm32.
    timeout: std::time::Duration,
    root: String,
}

impl OllamaDiscover {
    pub fn new(base_url: Url, timeout: Duration) -> Self {
        Self {
            http: super::http::credentialed_client(timeout),
            timeout,
            root: ollama_root(&base_url),
        }
    }

    /// A model's capabilities and context window from `/api/show`. A model it does not
    /// describe gets the guess from its name.
    async fn describe(&self, name: String) -> DiscoveredModel {
        let url = format!("{}/api/show", self.root);
        let show = match super::http::usable(&self.http) {
            Ok(http) => {
                let request = http.post(&url).json(&serde_json::json!({ "model": name }));
                super::http::fetch_json(request, &url, "", self.timeout)
                    .await
                    .ok()
            }
            Err(_) => None,
        };
        let mut capabilities: Vec<AiCapability> = show
            .as_ref()
            .and_then(|show| show.get("capabilities")?.as_array().cloned())
            .into_iter()
            .flatten()
            .filter_map(|c| match c.as_str()? {
                "completion" => Some(AiCapability::Chat),
                "embedding" => Some(AiCapability::Embeddings),
                _ => None,
            })
            .collect();
        if capabilities.is_empty() {
            capabilities = guess_capabilities(EndpointKind::Ollama, &name);
        }
        let context_length = show
            .as_ref()
            .and_then(|show| show.get("model_info")?.as_object().cloned())
            .and_then(|info| {
                info.iter()
                    .find(|(key, _)| key.ends_with(".context_length"))
                    .and_then(|(_, value)| value.as_u64())
            })
            .map(|n| n.min(u64::from(u32::MAX)) as u32);
        DiscoveredModel {
            id: name,
            capabilities,
            context_length,
        }
    }
}

#[cfg_attr(not(target_arch = "wasm32"), async_trait::async_trait)]
#[cfg_attr(target_arch = "wasm32", async_trait::async_trait(?Send))]
impl Discover for OllamaDiscover {
    async fn list_models(&self) -> Result<Vec<DiscoveredModel>> {
        let url = format!("{}/api/tags", self.root);
        let json = super::http::fetch_json(
            super::http::usable(&self.http)?.get(&url),
            &url,
            "",
            self.timeout,
        )
        .await?;
        // A 200 without the list is no listing: the endpoint would count as reachable.
        if !json.get("models").is_some_and(|models| models.is_array()) {
            return Err(anyhow!("{url} answered without a model list"));
        }
        let names = model_names_from_tags(&json);
        Ok(futures::future::join_all(names.into_iter().map(|name| self.describe(name))).await)
    }
}

/// How long a pull may go without a progress line before it counts as stalled. A layer
/// download reports progress many times a second; verifying a large blob can be silent
/// for a while.
const PULL_IDLE_TIMEOUT: Duration = Duration::from_secs(300);

/// The longest progress line a pull reads. Ollama's are about 200 bytes.
const MAX_PULL_LINE: usize = 64 * 1024;

/// One progress line of `POST /api/pull`.
#[derive(Debug, Clone, PartialEq)]
pub struct PullProgress {
    /// Ollama's step: `pulling manifest`, `downloading <digest>`, `verifying sha256 digest`,
    /// `success`.
    pub status: String,
    /// 0..100 of the layer being downloaded, when the line says.
    pub percent: Option<f64>,
}

/// Read one ndjson line of a pull. `None` for a line that is not a progress object; an
/// `{"error": …}` line is the pull failing.
pub fn pull_progress(line: &str) -> Result<Option<PullProgress>> {
    let Ok(json) = serde_json::from_str::<serde_json::Value>(line.trim()) else {
        return Ok(None);
    };
    if let Some(error) = json.get("error").and_then(|e| e.as_str()) {
        return Err(anyhow!("Ollama could not pull the model: {error}"));
    }
    let Some(status) = json.get("status").and_then(|s| s.as_str()) else {
        return Ok(None);
    };
    let total = json
        .get("total")
        .and_then(|t| t.as_f64())
        .filter(|t| *t > 0.0);
    let completed = json.get("completed").and_then(|c| c.as_f64());
    Ok(Some(PullProgress {
        status: status.to_string(),
        percent: total.map(|total| (completed.unwrap_or(0.0) / total * 100.0).min(100.0)),
    }))
}

/// Pull `model` onto the Ollama at `base_url` (`POST /api/pull`), handing each progress
/// line to `on_progress`. Done when Ollama reports `success`.
pub async fn pull_model(
    base_url: &Url,
    model: &str,
    mut on_progress: impl FnMut(PullProgress) + Send,
) -> Result<()> {
    use futures::StreamExt;

    let url = format!("{}/api/pull", ollama_root(base_url));
    // No overall timeout: a pull runs as long as the download does. A stall is caught
    // before the answer starts and per line after.
    let builder = reqwest::Client::builder();
    // wasm32's fetch backend exposes neither redirects nor a connect timeout;
    // `PULL_IDLE_TIMEOUT` below still bounds the wait for the response headers.
    #[cfg(not(target_arch = "wasm32"))]
    let builder = builder
        .redirect(reqwest::redirect::Policy::none())
        .connect_timeout(Duration::from_secs(10));
    let http = builder.build().expect("the HTTP client builds");
    let request = http
        .post(&url)
        .json(&serde_json::json!({ "model": model, "stream": true }))
        .send();
    let response = crate::rt::time::timeout(PULL_IDLE_TIMEOUT, request)
        .await
        .map_err(|_| anyhow!("{url} did not answer the pull of {model} in {PULL_IDLE_TIMEOUT:?}"))?
        .map_err(|e| anyhow!("Could not reach {url}: {e}"))?;
    if !response.status().is_success() {
        return Err(super::http::UpstreamStatus::read(response, &url, "")
            .await
            .into());
    }

    let mut stream = response.bytes_stream();
    let mut buffer: Vec<u8> = Vec::new();
    // Moved by each progress line only: bytes that never end a line are no progress.
    let mut deadline = crate::rt::time::TimerInstant::now() + PULL_IDLE_TIMEOUT;
    loop {
        let next = crate::rt::time::timeout_at(deadline, stream.next())
            .await
            .map_err(|_| {
                anyhow!("The pull of {model} stalled: no progress for {PULL_IDLE_TIMEOUT:?}")
            })?;
        let Some(chunk) = next else {
            return Err(anyhow!(
                "The pull of {model} ended before Ollama reported success"
            ));
        };
        buffer.extend_from_slice(&chunk.map_err(|e| anyhow!("The pull of {model} failed: {e}"))?);
        while let Some(newline) = buffer.iter().position(|b| *b == b'\n') {
            let line: Vec<u8> = buffer.drain(..=newline).collect();
            if let Some(progress) = pull_progress(&String::from_utf8_lossy(&line))? {
                deadline = crate::rt::time::TimerInstant::now() + PULL_IDLE_TIMEOUT;
                let done = progress.status == "success";
                on_progress(progress);
                if done {
                    return Ok(());
                }
            }
        }
        // What is left is one unfinished line.
        if buffer.len() > MAX_PULL_LINE {
            return Err(anyhow!(
                "The pull of {model} failed: a progress line is longer than {MAX_PULL_LINE} bytes"
            ));
        }
    }
}

/// Delete `model` from the Ollama at `base_url` (`DELETE /api/delete`).
pub async fn delete_model(base_url: &Url, model: &str) -> Result<()> {
    delete_model_within(base_url, model, Duration::from_secs(30)).await
}

/// [`delete_model`] with an explicit `deadline`. One deadline covers the send and the
/// error-body read: on wasm, fetch resolves the send at the headers, so a server that
/// answers an error status and stalls its body would otherwise hold the read for ever.
pub async fn delete_model_within(base_url: &Url, model: &str, deadline: Duration) -> Result<()> {
    let url = format!("{}/api/delete", ollama_root(base_url));
    let request = super::http::usable(&super::http::credentialed_client(deadline))?
        .delete(&url)
        .json(&serde_json::json!({ "model": model }));
    let attempt = async {
        let response = super::http::send_within(request, &url, "", deadline)
            .await
            .map_err(|e| anyhow!("Could not reach {url}: {e}"))?;
        if !response.status().is_success() {
            return Err(super::http::UpstreamStatus::read(response, &url, "")
                .await
                .into());
        }
        Ok(())
    };
    match crate::rt::time::timeout(deadline, attempt).await {
        Ok(answer) => answer,
        Err(_) => Err(super::http::UpstreamUnreachable {
            url: url.clone(),
            timed_out: true,
            detail: format!("no complete answer in {deadline:?}"),
        }
        .into()),
    }
}

/// Extract model names from Ollama's `/api/tags` response.
///
/// `{"models": [{"name": "qwen3:32b", ...}, ...]}` — the `name` field
/// includes the tag, which is what `model` in a chat request expects.
fn model_names_from_tags(json: &serde_json::Value) -> Vec<String> {
    json.get("models")
        .and_then(|m| m.as_array())
        .map(|entries| {
            entries
                .iter()
                .filter_map(|entry| entry.get("name")?.as_str().map(|s| s.to_string()))
                .collect()
        })
        .unwrap_or_default()
}

// ---------------------------------------------------------------------------
// Wire types
// ---------------------------------------------------------------------------

#[derive(Serialize)]
struct ChatRequestBody {
    model: String,
    messages: Vec<WireMessage>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tools: Vec<WireTool>,
    /// Controls whether Ollama streams ndjson lines.
    stream: bool,
    options: ChatOptions,
    /// A JSON schema the reply must match (`ChatRequest::json_schema`). Ollama's
    /// `/api/chat` takes it as `format`: "Format can be `json` or a JSON schema"
    /// (docs/api.md).
    #[serde(skip_serializing_if = "Option::is_none")]
    format: Option<serde_json::Value>,
    /// Disable the thinking channel (`ChatRequest::disable_thinking`). Sent
    /// only when `/api/show` listed `thinking`; omitted otherwise so a model
    /// that rejects the field is not failed by it.
    #[serde(skip_serializing_if = "Option::is_none")]
    think: Option<bool>,
}

#[derive(Serialize)]
struct ChatOptions {
    num_ctx: u32,
    /// Cap on generated tokens (`ChatRequest::max_output_tokens`). Omitted
    /// when the caller set none, so Ollama keeps its own default.
    #[serde(skip_serializing_if = "Option::is_none")]
    num_predict: Option<u32>,
}

#[derive(Serialize)]
struct WireMessage {
    role: &'static str,
    content: String,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tool_calls: Vec<WireToolCall>,
}

#[derive(Serialize)]
struct WireTool {
    #[serde(rename = "type")]
    kind: &'static str,
    function: WireToolFunction,
}

#[derive(Serialize)]
struct WireToolFunction {
    name: String,
    description: String,
    parameters: serde_json::Value,
}

/// A tool call on the wire — wraps name + arguments in a `function` envelope,
/// matching the OpenAI-like shape Ollama uses.
#[derive(Serialize, Deserialize, Clone)]
struct WireToolCall {
    #[serde(default)]
    id: Option<String>,
    function: WireToolCallFunction,
}

#[derive(Serialize, Deserialize, Clone)]
struct WireToolCallFunction {
    name: String,
    /// Ollama returns arguments as a parsed object, not a JSON string.
    arguments: serde_json::Value,
}

#[derive(Deserialize)]
struct ChatResponse {
    message: Option<ResponseMessage>,
    #[serde(default)]
    done: bool,
    /// Why generation stopped. `"length"` means the reply was cut at
    /// `num_predict` or the window.
    #[serde(default)]
    done_reason: Option<String>,
    #[serde(default)]
    prompt_eval_count: Option<u64>,
    #[serde(default)]
    eval_count: Option<u64>,
    /// Set when Ollama reports an error (e.g. model not found, out of memory).
    /// May appear with HTTP 200 on some Ollama versions.
    #[serde(default)]
    error: Option<String>,
}

#[derive(Deserialize)]
struct ResponseMessage {
    #[serde(default)]
    content: String,
    #[serde(default)]
    tool_calls: Vec<WireToolCall>,
}

// ---------------------------------------------------------------------------
// Conversion
// ---------------------------------------------------------------------------

fn role_str(role: ChatRole) -> &'static str {
    match role {
        ChatRole::System => "system",
        ChatRole::User => "user",
        ChatRole::Assistant => "assistant",
    }
}

/// Build a wire message from a neutral turn.
///
/// Tool results go as a `tool` role message.  Tool calls on assistant turns
/// carry the calls array so the model sees its own prior invocations.
fn to_wire_message(turn: &ChatTurn) -> WireMessage {
    // Tool result → role: "tool"
    if turn.tool_result_for.is_some() {
        return WireMessage {
            role: "tool",
            content: turn.content.clone(),
            tool_calls: Vec::new(),
        };
    }

    let tool_calls: Vec<WireToolCall> = turn
        .tool_calls
        .iter()
        .map(|call| WireToolCall {
            id: Some(call.id.clone()),
            function: WireToolCallFunction {
                name: call.name.clone(),
                arguments: call.arguments.clone(),
            },
        })
        .collect();

    WireMessage {
        role: role_str(turn.role),
        content: turn.content.clone(),
        tool_calls,
    }
}

fn to_wire_tool(spec: &ToolSpec) -> WireTool {
    WireTool {
        kind: "function",
        function: WireToolFunction {
            name: spec.name.clone(),
            description: spec.description.clone(),
            parameters: spec.parameters.clone(),
        },
    }
}

/// Extract tool calls from the response message.
///
/// Ollama returns `arguments` as a parsed object.  The id field may be absent;
/// we generate one from the index to satisfy callers that need correlation.
fn extract_tool_calls(wire_calls: &[WireToolCall]) -> Vec<ToolCall> {
    wire_calls
        .iter()
        .enumerate()
        .map(|(i, call)| ToolCall {
            id: call.id.clone().unwrap_or_else(|| format!("call_{i}")),
            name: call.function.name.clone(),
            arguments: call.function.arguments.clone(),
        })
        .collect()
}

// ---------------------------------------------------------------------------
// Trait implementation
// ---------------------------------------------------------------------------

#[cfg_attr(not(target_arch = "wasm32"), async_trait::async_trait)]
#[cfg_attr(target_arch = "wasm32", async_trait::async_trait(?Send))]
impl RemoteChat for OllamaChat {
    fn supports_native_tools(&self) -> bool {
        true
    }

    /// The `num_ctx` the request goes out at — the same resolution `chat`
    /// and `chat_stream` make, from the same per-model cache.
    async fn context_window_tokens(&self, model: &str) -> Option<u32> {
        Some(self.resolve_num_ctx(model).await)
    }

    /// What `resolve_num_ctx` answers when `/api/show` cannot be read —
    /// the `num_ctx` the request goes out at then, too.
    fn context_window_fallback_tokens(&self) -> Option<u32> {
        Some(self.fallback_num_ctx())
    }

    async fn chat(&self, request: ChatRequest) -> Result<ChatReply> {
        request.refuse_openai_options("Ollama's native API")?;
        let body = self.request_body(&request, false).await;

        let response = super::http::send_within(
            self.http.post(&self.endpoint).json(&body),
            &self.endpoint,
            "",
            REQUEST_TIMEOUT,
        )
        .await?;

        if !response.status().is_success() {
            let error: anyhow::Error =
                super::http::UpstreamStatus::read(response, &self.endpoint, "")
                    .await
                    .into();
            super::http::log_upstream_error("Ollama", &error);
            return Err(error);
        }

        let parsed: ChatResponse = super::http::read_json(response)
            .await
            .map_err(|e| anyhow!("Could not read Ollama response: {e}"))?;

        // Surface provider errors before attempting to read the message.
        if let Some(err) = parsed.error {
            return Err(anyhow!("Ollama error: {err}"));
        }

        let message = parsed
            .message
            .ok_or_else(|| anyhow!("Ollama response contained no message"))?;

        let tool_calls = extract_tool_calls(&message.tool_calls);

        Ok(ChatReply {
            text: message.content,
            tool_calls,
            usage: ChatUsage {
                input_tokens: parsed.prompt_eval_count,
                output_tokens: parsed.eval_count,
                ..Default::default()
            },
            stop_reason: parsed.done_reason,
        })
    }

    async fn chat_stream(
        &self,
        request: ChatRequest,
        tokens: mpsc::UnboundedSender<String>,
    ) -> Result<ChatReply> {
        use futures::StreamExt;

        request.refuse_openai_options("Ollama's native API")?;
        let body = self.request_body(&request, true).await;

        let response = super::http::send_within(
            self.http.post(&self.endpoint).json(&body),
            &self.endpoint,
            "",
            REQUEST_TIMEOUT,
        )
        .await?;

        if !response.status().is_success() {
            let error: anyhow::Error =
                super::http::UpstreamStatus::read(response, &self.endpoint, "")
                    .await
                    .into();
            super::http::log_upstream_error("Ollama", &error);
            return Err(error);
        }

        let mut stream = response.bytes_stream();
        let mut buffer: Vec<u8> = Vec::new();
        let mut text = String::new();
        let mut tool_calls = Vec::new();
        let mut usage = ChatUsage::default();

        while let Some(chunk) = stream.next().await {
            let chunk = chunk.map_err(|e| anyhow!("Ollama stream failed: {e}"))?;
            buffer.extend_from_slice(&chunk);

            // Ollama streams ndjson: one JSON object per line.
            while let Some(newline) = buffer.iter().position(|b| *b == b'\n') {
                let line: Vec<u8> = buffer.drain(..=newline).collect();
                let line = String::from_utf8_lossy(&line);
                let line = line.trim();

                if line.is_empty() {
                    continue;
                }

                let parsed: ChatResponse = match serde_json::from_str(line) {
                    Ok(p) => p,
                    Err(_) => continue,
                };

                // Surface provider errors before reading the message.
                if let Some(err) = parsed.error {
                    return Err(anyhow!("Ollama error: {err}"));
                }

                if let Some(ref message) = parsed.message {
                    if !message.content.is_empty() {
                        text.push_str(&message.content);
                        if tokens.send(message.content.clone()).is_err() {
                            // Consumer hung up.
                            return Ok(ChatReply {
                                text,
                                tool_calls,
                                usage,
                                stop_reason: None,
                            });
                        }
                    }

                    if !message.tool_calls.is_empty() {
                        tool_calls = extract_tool_calls(&message.tool_calls);
                    }
                }

                if parsed.done {
                    usage = ChatUsage {
                        input_tokens: parsed.prompt_eval_count,
                        output_tokens: parsed.eval_count,
                        ..Default::default()
                    };
                }
            }
        }

        Ok(ChatReply {
            text,
            tool_calls,
            usage,
            stop_reason: None,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn url(s: &str) -> Url {
        Url::parse(s).expect("test URL parses")
    }

    #[test]
    fn the_endpoint_strips_a_trailing_v1() {
        let client = OllamaChat::new("", url("http://localhost:11434/v1"), None);
        assert_eq!(client.endpoint, "http://localhost:11434/api/chat");
    }

    #[test]
    fn a_bare_origin_gets_api_chat_appended() {
        let client = OllamaChat::new("", url("http://localhost:11434"), None);
        assert_eq!(client.endpoint, "http://localhost:11434/api/chat");
    }

    #[test]
    fn a_trailing_slash_is_tolerated() {
        let client = OllamaChat::new("", url("http://localhost:11434/"), None);
        assert_eq!(client.endpoint, "http://localhost:11434/api/chat");
    }

    #[test]
    fn model_names_are_read_from_the_tags_response() {
        let json = serde_json::json!({
            "models": [
                {"name": "qwen3:32b", "size": 19000000000_u64},
                {"name": "llama3.1:8b", "size": 4700000000_u64},
            ]
        });
        assert_eq!(
            model_names_from_tags(&json),
            vec!["qwen3:32b", "llama3.1:8b"]
        );
    }

    #[test]
    fn an_entry_without_a_name_is_skipped() {
        let json = serde_json::json!({
            "models": [
                {"name": "a"},
                {"size": 100},
                {"name": "b"},
            ]
        });
        assert_eq!(model_names_from_tags(&json), vec!["a", "b"]);
    }

    #[test]
    fn a_response_with_no_models_array_lists_nothing() {
        assert_eq!(
            model_names_from_tags(&serde_json::json!({"error": "nope"})),
            Vec::<String>::new()
        );
    }

    #[test]
    fn this_provider_advertises_native_tool_support() {
        let client = OllamaChat::new("", url("http://localhost:11434"), None);
        assert!(client.supports_native_tools());
    }

    #[test]
    fn tool_calls_are_extracted_with_generated_ids_when_absent() {
        let wire = vec![WireToolCall {
            id: None,
            function: WireToolCallFunction {
                name: "search".into(),
                arguments: serde_json::json!({"q": "x"}),
            },
        }];

        let calls = extract_tool_calls(&wire);
        assert_eq!(calls.len(), 1);
        assert_eq!(calls[0].id, "call_0");
        assert_eq!(calls[0].name, "search");
        assert_eq!(calls[0].arguments["q"], "x");
    }

    #[test]
    fn tool_calls_preserve_provided_ids() {
        let wire = vec![WireToolCall {
            id: Some("toolu_99".into()),
            function: WireToolCallFunction {
                name: "count".into(),
                arguments: serde_json::json!({}),
            },
        }];

        let calls = extract_tool_calls(&wire);
        assert_eq!(calls[0].id, "toolu_99");
    }

    #[test]
    fn a_tool_result_turn_becomes_a_tool_role_message() {
        let turn = ChatTurn::tool_result("call_0", "42");
        let wire = to_wire_message(&turn);
        assert_eq!(wire.role, "tool");
        assert_eq!(wire.content, "42");
    }

    #[test]
    fn an_assistant_turn_with_calls_carries_them() {
        let turn = ChatTurn::assistant_calling(
            "Let me look that up.",
            vec![ToolCall {
                id: "call_0".into(),
                name: "search".into(),
                arguments: serde_json::json!({"q": "x"}),
            }],
        );

        let wire = to_wire_message(&turn);
        assert_eq!(wire.role, "assistant");
        assert_eq!(wire.content, "Let me look that up.");
        assert_eq!(wire.tool_calls.len(), 1);
        assert_eq!(wire.tool_calls[0].function.name, "search");
    }

    #[test]
    fn a_tool_spec_serialises_in_the_function_wrapper() {
        let wire = to_wire_tool(&ToolSpec {
            name: "search".into(),
            description: "find things".into(),
            parameters: serde_json::json!({"type": "object"}),
        });

        let json = serde_json::to_value(&wire).expect("tool serialises");
        assert_eq!(json["type"], "function");
        assert_eq!(json["function"]["name"], "search");
        assert_eq!(json["function"]["parameters"]["type"], "object");
    }

    #[test]
    fn the_request_body_carries_num_ctx_and_tools() {
        let body = ChatRequestBody {
            model: "qwen3:32b".into(),
            messages: vec![WireMessage {
                role: "user",
                content: "hello".into(),
                tool_calls: Vec::new(),
            }],
            tools: vec![to_wire_tool(&ToolSpec {
                name: "test".into(),
                description: "a test tool".into(),
                parameters: serde_json::json!({"type": "object"}),
            })],
            stream: false,
            options: ChatOptions {
                num_ctx: DEFAULT_MAX_NUM_CTX,
                num_predict: None,
            },
            format: None,
            think: None,
        };

        let json = serde_json::to_value(&body).expect("body serialises");
        assert_eq!(json["options"]["num_ctx"], DEFAULT_MAX_NUM_CTX);
        assert_eq!(json["tools"][0]["type"], "function");
        assert_eq!(json["stream"], false);
    }

    #[test]
    fn empty_tools_are_omitted_from_the_body() {
        let body = ChatRequestBody {
            model: "qwen3:32b".into(),
            messages: vec![WireMessage {
                role: "user",
                content: "hello".into(),
                tool_calls: Vec::new(),
            }],
            tools: Vec::new(),
            stream: false,
            options: ChatOptions {
                num_ctx: FALLBACK_NUM_CTX,
                num_predict: None,
            },
            format: None,
            think: None,
        };

        let json = serde_json::to_value(&body).expect("body serialises");
        assert!(json.get("tools").is_none());
    }
}

/// Wire-level tests against a mock server.
#[cfg(test)]
mod wire_tests {
    use super::*;
    use mockito::Matcher;
    use serde_json::json;

    fn turns() -> Vec<ChatTurn> {
        vec![ChatTurn::system("be terse"), ChatTurn::user("hello")]
    }

    /// Mock `/api/show` to return model info with a given context length.
    async fn mock_show(server: &mut mockito::ServerGuard, ctx_len: u64) -> mockito::Mock {
        server
            .mock("POST", "/api/show")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(
                json!({
                    "model_info": {
                        "general.architecture": "qwen3",
                        "qwen3.context_length": ctx_len,
                    }
                })
                .to_string(),
            )
            .create_async()
            .await
    }

    /// Mock `/api/show` to return a 404 (model not found).
    async fn mock_show_missing(server: &mut mockito::ServerGuard) -> mockito::Mock {
        server
            .mock("POST", "/api/show")
            .with_status(404)
            .with_body(r#"{"error":"model not found"}"#)
            .create_async()
            .await
    }

    #[tokio::test]
    async fn a_completion_is_posted_to_api_chat() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let mock = server
            .mock("POST", "/api/chat")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "hi"},
                    "done": true,
                    "done_reason": "stop",
                    "prompt_eval_count": 10,
                    "eval_count": 2,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let reply = client
            .chat(ChatRequest::new("qwen3:32b", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
        assert_eq!(reply.text, "hi");
        assert_eq!(reply.usage.input_tokens, Some(10));
        assert_eq!(reply.usage.output_tokens, Some(2));
    }

    #[tokio::test]
    async fn a_json_schema_goes_out_as_format() {
        let schema = json!({ "type": "object", "required": ["tool_calls"] });
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(Matcher::PartialJson(json!({ "format": schema })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "{\"tool_calls\":[]}"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("qwen3:32b", turns()).with_json_schema(Some(schema.clone())))
            .await
            .expect("a constrained completion is not refused");
        mock.assert_async().await;
    }

    /// `/api/show` listing `thinking`, so a no-thinking request may send the field.
    async fn mock_show_thinking(server: &mut mockito::ServerGuard, ctx_len: u64) -> mockito::Mock {
        server
            .mock("POST", "/api/show")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(
                json!({
                    "capabilities": ["completion", "thinking"],
                    "model_info": { "qwen3.context_length": ctx_len }
                })
                .to_string(),
            )
            .create_async()
            .await
    }

    #[tokio::test]
    async fn a_no_thinking_request_sends_think_false_and_num_predict_when_the_model_thinks() {
        // Interpretation of a thinking model (staging qwen3): without these
        // the model thinks until the window is full and the answer is empty.
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_thinking(&mut server, 49152).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(Matcher::PartialJson(json!({
                "think": false,
                "options": { "num_ctx": 49152, "num_predict": 2048 }
            })))
            .with_status(200)
            .with_body(
                json!({"message": {"role": "assistant", "content": "{}"}, "done": true})
                    .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("qwen3.8", turns()).with_generation(true, Some(2048)))
            .await
            .expect("a no-thinking completion is accepted");
        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_failed_show_is_not_remembered_as_no_thinking() {
        let mut server = mockito::Server::new_async().await;
        let failing = server
            .mock("POST", "/api/show")
            .with_status(500)
            .expect_at_least(1)
            .create_async()
            .await;
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let request = ChatRequest::new("qwen3.8", turns()).with_generation(true, Some(512));
        let first = serde_json::to_value(client.request_body(&request, false).await).unwrap();
        assert!(first.get("think").is_none(), "{first}");
        failing.assert_async().await;
        failing.remove_async().await;

        // The server is back: the next request asks again and learns the model thinks.
        let _show = mock_show_thinking(&mut server, 49152).await;
        let second = serde_json::to_value(client.request_body(&request, false).await).unwrap();
        assert_eq!(second["think"], false, "{second}");
    }

    #[tokio::test]
    async fn a_no_thinking_request_omits_think_when_the_model_has_no_thinking_capability() {
        // Some Ollama versions answer 400 "does not support thinking" when
        // `think` is sent to a model whose capabilities omit it.
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 8192).await;
        let mock = server
            .mock("POST", "/api/chat")
            // `think` is asserted absent below, from the body mockito recorded:
            // its regex engine has no lookahead, and a matcher panic aborts
            // the test process.
            .match_body(Matcher::PartialJson(
                json!({ "options": { "num_predict": 512 } }),
            ))
            .with_status(200)
            .with_body(
                json!({"message": {"role": "assistant", "content": "{}"}, "done": true})
                    .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("llama3.1", turns()).with_generation(true, Some(512)))
            .await
            .expect("omitting think does not fail the completion");
        mock.assert_async().await;
        let sent = serde_json::to_value(
            client
                .request_body(
                    &ChatRequest::new("llama3.1", turns()).with_generation(true, Some(512)),
                    false,
                )
                .await,
        )
        .unwrap();
        assert!(
            sent.get("think").is_none(),
            "think must not be sent to a model without the capability: {sent}"
        );
        assert_eq!(sent["options"]["num_predict"], 512);
    }

    #[tokio::test]
    async fn num_ctx_comes_from_the_model_via_api_show() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "model": "qwen3:32b",
                "options": {"num_ctx": 32768},
                "stream": false,
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("qwen3:32b", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    /// Mock `/api/show` for a tag made from a Modelfile (`FROM qwen3.8:27b`,
    /// `PARAMETER num_ctx 49152`): `model_info` keeps the base model's window,
    /// `parameters` holds the tag's own `num_ctx`.
    async fn mock_show_modelfile_tag(
        server: &mut mockito::ServerGuard,
        base_window: u64,
        tag_num_ctx: u32,
    ) -> mockito::Mock {
        server
            .mock("POST", "/api/show")
            .with_status(200)
            .with_body(
                json!({
                    "parameters": format!(
                        "num_ctx                        {tag_num_ctx}\nstop                           \"<|im_end|>\""
                    ),
                    "model_info": { "qwen3.context_length": base_window },
                    "capabilities": ["completion", "tools", "thinking"],
                })
                .to_string(),
            )
            .create_async()
            .await
    }

    #[tokio::test]
    async fn a_modelfile_num_ctx_wins_over_the_base_models_window() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_modelfile_tag(&mut server, 262_144, 49_152).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": 49_152},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        // No `max_num_ctx`: the default cap (131072) is above the tag's window.
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        assert_eq!(
            client.context_window_tokens("qwen3.8-27b-48k").await,
            Some(49_152),
            "the budget is sized from the tag's own window"
        );
        client
            .chat(ChatRequest::new("qwen3.8-27b-48k", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_modelfile_num_ctx_above_the_base_window_is_held_to_the_base_window() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_modelfile_tag(&mut server, 8_192, 32_768).await;
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        assert_eq!(
            client.context_window_tokens("small-model-32k").await,
            Some(8_192)
        );
    }

    #[tokio::test]
    async fn a_modelfile_num_ctx_is_still_capped_at_max_num_ctx() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_modelfile_tag(&mut server, 262_144, 49_152).await;
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), Some(16_384));
        assert_eq!(
            client.context_window_tokens("qwen3.8-27b-48k").await,
            Some(16_384)
        );
    }

    #[tokio::test]
    async fn a_modelfile_num_ctx_of_zero_falls_back_to_the_base_window() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_modelfile_tag(&mut server, 8_192, 0).await;
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        assert_eq!(
            client.context_window_tokens("zero-ctx-tag").await,
            Some(8_192)
        );
    }

    #[tokio::test]
    async fn large_model_ctx_is_capped_at_max() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 1_048_576).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": DEFAULT_MAX_NUM_CTX},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("big-model:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_context_length_beyond_u32_is_capped_not_wrapped() {
        let mut server = mockito::Server::new_async().await;
        // Truncated to u32 this is 1024 — a wrap would request a tiny window.
        let _show = mock_show(&mut server, (1u64 << 32) + 1024).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": DEFAULT_MAX_NUM_CTX},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("huge-model:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_configured_max_num_ctx_overrides_the_default_cap() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 1_048_576).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": 8192},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), Some(8192));
        client
            .chat(ChatRequest::new("big-model:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_configured_cap_does_not_inflate_a_smaller_model_window() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 4096).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": 4096},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), Some(131_072));
        client
            .chat(ChatRequest::new("small-model:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn the_show_fallback_respects_a_configured_ceiling() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_missing(&mut server).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": 1024},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), Some(1024));
        client
            .chat(ChatRequest::new("missing:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn show_failure_falls_back_to_conservative_ctx() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show_missing(&mut server).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "options": {"num_ctx": FALLBACK_NUM_CTX},
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": "ok"},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(ChatRequest::new("missing:latest", turns()))
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn tools_go_out_in_the_function_wrapper() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({
                "tools": [{
                    "type": "function",
                    "function": {
                        "name": "search",
                        "description": "find things",
                        "parameters": {"type": "object"},
                    },
                }],
            })))
            .with_status(200)
            .with_body(
                json!({
                    "message": {"role": "assistant", "content": ""},
                    "done": true,
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        client
            .chat(
                ChatRequest::new("qwen3:32b", turns()).with_tools(vec![ToolSpec {
                    name: "search".into(),
                    description: "find things".into(),
                    parameters: json!({"type": "object"}),
                }]),
            )
            .await
            .expect("completion succeeds");

        mock.assert_async().await;
    }

    #[tokio::test]
    async fn a_tool_call_response_comes_back_as_a_structured_call() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        server
            .mock("POST", "/api/chat")
            .with_status(200)
            .with_body(
                json!({
                    "message": {
                        "role": "assistant",
                        "content": "",
                        "tool_calls": [{
                            "function": {
                                "name": "search",
                                "arguments": {"q": "rust"},
                            },
                        }],
                    },
                    "done": true,
                    "done_reason": "stop",
                })
                .to_string(),
            )
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let reply = client
            .chat(ChatRequest::new("qwen3:32b", turns()))
            .await
            .expect("completion succeeds");

        assert_eq!(reply.tool_calls.len(), 1);
        assert_eq!(reply.tool_calls[0].name, "search");
        assert_eq!(reply.tool_calls[0].arguments["q"], "rust");
        assert_eq!(reply.tool_calls[0].id, "call_0");
    }

    #[tokio::test]
    async fn a_server_error_surfaces_the_response_body() {
        let mut server = mockito::Server::new_async().await;
        // /api/show may or may not fire before the 500 — does not matter
        let _show = mock_show(&mut server, 32768).await;
        server
            .mock("POST", "/api/chat")
            .with_status(500)
            .with_body(r#"{"error":"model not found"}"#)
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let error = client
            .chat(ChatRequest::new("qwen3:32b", turns()))
            .await
            .expect_err("a 500 is an error");

        let msg = error.to_string();
        assert!(msg.contains("500"), "got: {msg}");
        assert!(msg.contains("model not found"), "got: {msg}");
    }

    #[tokio::test]
    async fn streamed_ndjson_yields_each_delta() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let ndjson = format!(
            "{}\n{}\n{}\n",
            json!({"message": {"role": "assistant", "content": "Hello"}, "done": false}),
            json!({"message": {"role": "assistant", "content": ", world"}, "done": false}),
            json!({"message": {"role": "assistant", "content": ""}, "done": true, "done_reason": "stop", "prompt_eval_count": 10, "eval_count": 5}),
        );

        let mock = server
            .mock("POST", "/api/chat")
            .match_body(mockito::Matcher::PartialJson(json!({"stream": true})))
            .with_status(200)
            .with_body(ndjson)
            .create_async()
            .await;

        let (tx, mut rx) = mpsc::unbounded_channel();
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let reply = client
            .chat_stream(ChatRequest::new("qwen3:32b", turns()), tx)
            .await
            .expect("stream succeeds");

        mock.assert_async().await;

        let mut deltas = Vec::new();
        while let Ok(delta) = rx.try_recv() {
            deltas.push(delta);
        }

        assert_eq!(deltas, vec!["Hello", ", world"]);
        assert_eq!(reply.text, "Hello, world");
        assert_eq!(reply.usage.input_tokens, Some(10));
        assert_eq!(reply.usage.output_tokens, Some(5));
    }

    #[tokio::test]
    async fn tool_calls_arrive_on_the_final_streamed_chunk() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        let ndjson = format!(
            "{}\n{}\n",
            json!({"message": {"role": "assistant", "content": "Let me search."}, "done": false}),
            json!({
                "message": {
                    "role": "assistant",
                    "content": "",
                    "tool_calls": [{"function": {"name": "search", "arguments": {"q": "x"}}}],
                },
                "done": true,
                "done_reason": "stop",
            }),
        );

        server
            .mock("POST", "/api/chat")
            .with_status(200)
            .with_body(ndjson)
            .create_async()
            .await;

        let (tx, _rx) = mpsc::unbounded_channel();
        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let reply = client
            .chat_stream(ChatRequest::new("qwen3:32b", turns()), tx)
            .await
            .expect("stream succeeds");

        assert_eq!(reply.text, "Let me search.");
        assert_eq!(reply.tool_calls.len(), 1);
        assert_eq!(reply.tool_calls[0].name, "search");
    }

    #[tokio::test]
    async fn a_listing_without_a_models_array_is_an_error() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/api/tags")
            .with_status(200)
            .with_body(r#"{"error":"nope"}"#)
            .create_async()
            .await;
        let error = OllamaDiscover::new(Url::parse(&server.url()).unwrap(), Duration::from_secs(5))
            .list_models()
            .await
            .unwrap_err();
        assert!(
            error.to_string().contains("without a model list"),
            "{error}"
        );
    }

    #[tokio::test]
    async fn listing_models_reads_the_tags_array() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("GET", "/api/tags")
            .with_status(200)
            .with_body(
                json!({
                    "models": [
                        {"name": "qwen3:32b"},
                        {"name": "llama3.1:8b"},
                        {"name": "nomic-embed-text"},
                    ]
                })
                .to_string(),
            )
            .create_async()
            .await;

        server
            .mock("POST", "/api/show")
            .match_body(Matcher::PartialJson(json!({ "model": "qwen3:32b" })))
            .with_status(200)
            .with_body(
                json!({
                    "capabilities": ["completion", "tools"],
                    "model_info": { "qwen3.context_length": 40960 },
                })
                .to_string(),
            )
            .create_async()
            .await;
        server
            .mock("POST", "/api/show")
            .match_body(Matcher::PartialJson(json!({ "model": "nomic-embed-text" })))
            .with_status(200)
            .with_body(json!({ "capabilities": ["embedding"] }).to_string())
            .create_async()
            .await;
        // `llama3.1:8b` has no /api/show answer: its capabilities are guessed.

        let discover =
            OllamaDiscover::new(Url::parse(&server.url()).unwrap(), Duration::from_secs(5));
        let models = discover.list_models().await.expect("listing succeeds");

        mock.assert_async().await;
        assert_eq!(
            models,
            vec![
                DiscoveredModel {
                    id: "qwen3:32b".into(),
                    capabilities: vec![AiCapability::Chat],
                    context_length: Some(40960),
                },
                DiscoveredModel {
                    id: "llama3.1:8b".into(),
                    capabilities: vec![AiCapability::Chat],
                    context_length: None,
                },
                DiscoveredModel {
                    id: "nomic-embed-text".into(),
                    capabilities: vec![AiCapability::Embeddings],
                    context_length: None,
                },
            ]
        );
    }

    #[test]
    fn pull_progress_reads_percent_status_and_errors() {
        assert_eq!(
            pull_progress(r#"{"status":"pulling manifest"}"#).unwrap(),
            Some(PullProgress {
                status: "pulling manifest".into(),
                percent: None
            })
        );
        assert_eq!(
            pull_progress(r#"{"status":"pulling 6a0746a1ec1a","digest":"sha256:6a07","total":200,"completed":50}"#)
                .unwrap(),
            Some(PullProgress { status: "pulling 6a0746a1ec1a".into(), percent: Some(25.0) })
        );
        assert_eq!(pull_progress("").unwrap(), None);
        assert_eq!(pull_progress("{\"digest\":\"x\"}").unwrap(), None);
        let error =
            pull_progress(r#"{"error":"pull model manifest: file does not exist"}"#).unwrap_err();
        assert!(error.to_string().contains("file does not exist"));
    }

    #[tokio::test]
    async fn a_pull_streams_progress_until_success() {
        let mut server = mockito::Server::new_async().await;
        let ndjson = [
            json!({ "status": "pulling manifest" }),
            json!({ "status": "pulling abc", "total": 100, "completed": 40 }),
            json!({ "status": "pulling abc", "total": 100, "completed": 100 }),
            json!({ "status": "success" }),
        ]
        .iter()
        .map(|line| format!("{line}\n"))
        .collect::<String>();
        let mock = server
            .mock("POST", "/api/pull")
            .match_body(Matcher::PartialJson(
                json!({ "model": "qwen3:8b", "stream": true }),
            ))
            .with_status(200)
            .with_body(ndjson)
            .create_async()
            .await;

        let mut seen = Vec::new();
        pull_model(&Url::parse(&server.url()).unwrap(), "qwen3:8b", |p| {
            seen.push(p)
        })
        .await
        .expect("the pull succeeds");

        mock.assert_async().await;
        let percents: Vec<Option<f64>> = seen.iter().map(|p| p.percent).collect();
        assert_eq!(percents, vec![None, Some(40.0), Some(100.0), None]);
        assert_eq!(seen.last().unwrap().status, "success");
    }

    #[tokio::test]
    async fn a_pull_that_ends_without_success_or_with_an_error_fails() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/api/pull")
            .with_status(200)
            .with_body("{\"status\":\"pulling manifest\"}\n{\"error\":\"no such model\"}\n")
            .create_async()
            .await;
        let error = pull_model(&Url::parse(&server.url()).unwrap(), "nope", |_| {})
            .await
            .unwrap_err();
        assert!(error.to_string().contains("no such model"), "{error}");

        let mut cut = mockito::Server::new_async().await;
        cut.mock("POST", "/api/pull")
            .with_status(200)
            .with_body("{\"status\":\"pulling manifest\"}\n")
            .create_async()
            .await;
        let error = pull_model(&Url::parse(&cut.url()).unwrap(), "m", |_| {})
            .await
            .unwrap_err();
        assert!(
            error.to_string().contains("before Ollama reported success"),
            "{error}"
        );
    }

    #[tokio::test]
    async fn a_pull_line_that_never_ends_fails() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/api/pull")
            .with_status(200)
            .with_body("x".repeat(MAX_PULL_LINE + 1))
            .create_async()
            .await;
        let error = pull_model(&Url::parse(&server.url()).unwrap(), "m", |_| {})
            .await
            .unwrap_err();
        assert!(error.to_string().contains("longer than"), "{error}");
    }

    // A server that takes the connection and never answers: the pull gives up.
    #[tokio::test(start_paused = true)]
    async fn a_pull_with_no_answer_times_out() {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = Url::parse(&format!("http://{}", listener.local_addr().unwrap())).unwrap();
        let silent = crate::rt::spawn(async move {
            let (socket, _) = listener.accept().await.unwrap();
            // Hold the connection open, unanswered.
            std::future::pending::<()>().await;
            drop(socket);
        });

        let error = pull_model(&url, "m", |_| {}).await.unwrap_err();

        assert!(error.to_string().contains("did not answer"), "{error}");
        silent.abort();
    }

    #[tokio::test]
    async fn a_delete_names_the_model_and_reports_a_missing_one() {
        let mut server = mockito::Server::new_async().await;
        let deleted = server
            .mock("DELETE", "/api/delete")
            .match_body(Matcher::PartialJson(json!({ "model": "qwen3:8b" })))
            .with_status(200)
            .create_async()
            .await;
        server
            .mock("DELETE", "/api/delete")
            .match_body(Matcher::PartialJson(json!({ "model": "gone" })))
            .with_status(404)
            .with_body(r#"{"error":"model 'gone' not found"}"#)
            .create_async()
            .await;
        let base = Url::parse(&server.url()).unwrap();
        delete_model(&base, "qwen3:8b").await.unwrap();
        deleted.assert_async().await;
        let error = delete_model(&base, "gone").await.unwrap_err();
        assert!(error.to_string().contains("404"), "{error}");
    }

    #[tokio::test]
    async fn an_unreachable_endpoint_names_the_url_it_tried() {
        let discover = OllamaDiscover::new(
            Url::parse("http://127.0.0.1:1/").unwrap(),
            Duration::from_secs(5),
        );
        let error = discover
            .list_models()
            .await
            .expect_err("nothing listens there");

        assert!(error.to_string().contains("127.0.0.1:1"), "got: {error}");
    }

    #[tokio::test]
    async fn a_provider_error_in_the_body_surfaces_the_message() {
        // Ollama may return HTTP 200 with {"error": "..."} in some error cases.
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        server
            .mock("POST", "/api/chat")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(r#"{"error":"model 'qwen3:70b' not found, try pulling it first"}"#)
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let error = client
            .chat(ChatRequest::new("qwen3:70b", turns()))
            .await
            .expect_err("an error body is an error");

        let msg = error.to_string();
        assert!(
            msg.contains("model 'qwen3:70b' not found"),
            "expected model error, got: {msg}"
        );
    }

    #[tokio::test]
    async fn a_provider_error_line_in_the_stream_surfaces_the_message() {
        let mut server = mockito::Server::new_async().await;
        let _show = mock_show(&mut server, 32768).await;
        // A stream that starts with an error line.
        let ndjson = format!(
            "{}\n",
            json!({"error": "out of memory, context length exceeded"})
        );
        server
            .mock("POST", "/api/chat")
            .with_status(200)
            .with_header("content-type", "application/x-ndjson")
            .with_body(ndjson)
            .create_async()
            .await;

        let client = OllamaChat::new("", Url::parse(&server.url()).unwrap(), None);
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let error = client
            .chat_stream(ChatRequest::new("qwen3:70b", turns()), tx)
            .await
            .expect_err("an error line is an error");

        let msg = error.to_string();
        assert!(
            msg.contains("out of memory"),
            "expected oom error, got: {msg}"
        );
    }
}
