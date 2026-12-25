//! Model providers — one trait per capability, one implementation per wire protocol.
//!
//! Anthropic is not OpenAI-shaped: it carries tools and tool results as structured
//! content blocks rather than text, and its prompt cache has to be addressed explicitly
//! with `cache_control` breakpoints. Ollama's native `/api/chat` sizes `num_ctx`. So the
//! provider is the seam: [`RemoteChat`] is what `ai_service` prompts an LLM through,
//! each implementation owns its own wire format, and nothing above this module knows
//! which one answered.
//!
//! Adding a provider: implement [`RemoteChat`] and [`discovery::Discover`], construct the
//! client in [`chat_client`] from the endpoint's protocol
//! ([`EndpointKind::protocol`](crate::types::EndpointKind::protocol)), and the listing in
//! [`discovery::discover_for`] from its [`EndpointKind`](crate::types::EndpointKind).

use anyhow::{anyhow, Result};
use tokio::sync::mpsc;

use crate::types::{Endpoint, ModelApiType};

pub mod anthropic;
pub mod audio;
pub mod discovery;
pub mod embed;
pub mod http;
pub mod ollama;
pub mod openai;

#[cfg(test)]
mod anthropic_e2e;

/// The chat client of `endpoint`, by its protocol. One per model: it holds a connection
/// pool, no per-request state.
///
/// Refuses a key that would cross the network in the clear. The endpoint handlers refuse
/// it too, but an endpoint saved before they did still loads through here, and would
/// otherwise send its key with every completion.
pub fn chat_client(endpoint: &Endpoint) -> Result<Box<dyn RemoteChat>> {
    if !endpoint.api_key.is_empty() && !http::is_transport_safe(&endpoint.base_url) {
        return Err(anyhow!(
            "{} ({})",
            http::CLEARTEXT_KEY_REFUSAL,
            endpoint.base_url
        ));
    }
    // The client is the key's one receiver: it sends the key to the provider.
    let api_key = endpoint.api_key.expose();
    let base_url = endpoint.base_url.clone();
    Ok(match endpoint.kind.protocol() {
        ModelApiType::OpenAi => {
            // The client's own timer is the one a stream sees (`within_endpoint_limits`
            // does not time a stream out). `request_timeout` is that bound: the
            // endpoint's value when it sets one, including a value over 600 s, else
            // the 600 s default. A second copy here would cap a stream again.
            let timeout =
                crate::ai_service::endpoints::request_timeout(endpoint, http::CHAT_REQUEST_TIMEOUT);
            Box::new(openai::OpenAiChat::with_timeout(
                api_key,
                base_url,
                endpoint.kind,
                timeout,
            ))
        }
        ModelApiType::Anthropic => Box::new(anthropic::AnthropicChat::new(api_key, base_url)),
        ModelApiType::Ollama => Box::new(ollama::OllamaChat::new(
            api_key,
            base_url,
            endpoint.max_num_ctx,
        )),
    })
}

/// Whether this executor's client for an API type passes tools as data.
///
/// The same fact as [`RemoteChat::supports_native_tools`], asked of a model
/// config rather than of a built client — the harness has to decide how to
/// render tools *before* it picks a client to call, so it cannot ask
/// the instance. Kept beside the trait, and covered by a test asserting the
/// two agree, because two answers drifting apart would route a model down a
/// path its client cannot serve.
///
/// Every client can. Whether a given model is handed tools is the model's own
/// flag on top of this (`Model::uses_native_tools`): OpenAI-shaped servers
/// differ per model in whether they honour `tools[]`.
pub fn api_type_supports_native_tools(api_type: &crate::types::ModelApiType) -> bool {
    match api_type {
        crate::types::ModelApiType::Anthropic => true,
        crate::types::ModelApiType::Ollama => true,
        crate::types::ModelApiType::OpenAi => true,
    }
}

/// Who is speaking in one turn of a conversation.
///
/// Smaller than either provider's role set, because a tool result is not a
/// fourth speaker: it is something said back to the model, which both wire
/// formats express as a user turn carrying a marker. That marker is
/// [`ChatTurn::tool_result_for`] rather than a role of its own.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChatRole {
    System,
    User,
    Assistant,
}

/// A tool the model may call.
///
/// `parameters` is a JSON Schema object. Providers rename the field to suit
/// their wire format — Anthropic calls it `input_schema` — but none of them
/// reinterpret it.
#[derive(Debug, Clone)]
pub struct ToolSpec {
    pub name: String,
    pub description: String,
    pub parameters: serde_json::Value,
}

/// A call the model asked for.
///
/// `arguments` is a parsed object, not the JSON string OpenAI puts on the
/// wire: every caller wants the object, and parsing it once here means a
/// malformed one is caught in the provider rather than three layers up.
///
/// Field-for-field the same as `harness::HarnessToolCall`, and deliberately
/// not shared with it. `harness` sits above this module and already carries an
/// import cycle its own guide asks nobody to widen. A provider reaching up
/// into it to save one struct would buy four lines and cost the layering.
/// `openai_compat::harness_bridge` owns the conversion, because it is the one
/// place that legitimately sees both.
#[derive(Debug, Clone, PartialEq)]
pub struct ToolCall {
    pub id: String,
    pub name: String,
    pub arguments: serde_json::Value,
}

/// One turn of a conversation, as the providers see it.
#[derive(Debug, Clone)]
pub struct ChatTurn {
    pub role: ChatRole,
    pub content: String,
    /// Tool calls this assistant turn made. Empty on every other turn.
    ///
    /// Carried so the model sees its own prior invocations on the next turn,
    /// which is what lets it correlate them with the results that follow.
    pub tool_calls: Vec<ToolCall>,
    /// Set when this turn is a tool *result*, naming the call it answers.
    ///
    /// Providers that express tool results structurally use the id; the ones
    /// that do not ignore it, because their callers rendered the result into
    /// `content` before it ever got here.
    pub tool_result_for: Option<String>,
}

impl ChatTurn {
    fn new(role: ChatRole, content: impl Into<String>) -> Self {
        Self {
            role,
            content: content.into(),
            tool_calls: Vec::new(),
            tool_result_for: None,
        }
    }

    pub fn system(content: impl Into<String>) -> Self {
        Self::new(ChatRole::System, content)
    }

    pub fn user(content: impl Into<String>) -> Self {
        Self::new(ChatRole::User, content)
    }

    pub fn assistant(content: impl Into<String>) -> Self {
        Self::new(ChatRole::Assistant, content)
    }

    /// An assistant turn that called tools.
    pub fn assistant_calling(content: impl Into<String>, tool_calls: Vec<ToolCall>) -> Self {
        Self {
            tool_calls,
            ..Self::new(ChatRole::Assistant, content)
        }
    }

    /// The result of one tool call, going back to the model.
    pub fn tool_result(call_id: impl Into<String>, content: impl Into<String>) -> Self {
        Self {
            tool_result_for: Some(call_id.into()),
            ..Self::new(ChatRole::User, content)
        }
    }
}

/// One completion request.
///
/// `model` is the provider's own model string (`gpt-4o`, `claude-opus-5`),
/// not AD4M's model id — resolution from one to the other happens before we
/// get here.
#[derive(Debug, Clone)]
pub struct ChatRequest {
    pub model: String,
    pub messages: Vec<ChatTurn>,
    /// Tools to advertise. Only ever non-empty for a provider whose
    /// [`RemoteChat::supports_native_tools`] is true — everything else has its
    /// tools rendered into the prompt before the request is built.
    pub tools: Vec<ToolSpec>,
    /// OpenAI's `tool_choice` (`"auto"`, `"required"`, `"none"`, or a named function),
    /// as the caller wrote it. Only the OpenAI-shaped client sends it; the others refuse
    /// a request carrying it rather than drop it.
    pub tool_choice: Option<serde_json::Value>,
    /// OpenAI's `response_format` (`json_object`, `json_schema`), as the caller wrote it.
    /// Same rule as `tool_choice`.
    pub response_format: Option<serde_json::Value>,
    /// A decoding constraint: the reply's text must be JSON matching this schema. Each
    /// provider sends it the way its server takes one (OpenAI-shaped: `response_format`
    /// `json_schema`, which llama-server, vLLM and OpenAI apply while decoding; Ollama's
    /// native API: `format`). A provider without such a field (Anthropic) sends the
    /// request without it, so the caller validates the reply whatever answered.
    /// Ignored when `response_format` is set: the caller's own format wins.
    pub json_schema: Option<serde_json::Value>,
    /// Ask the model not to spend the window on a thinking channel. Sent only
    /// where the endpoint accepts it: Ollama's `think: false` when `/api/show`
    /// lists the `thinking` capability, llama-server's
    /// `chat_template_kwargs.enable_thinking`. A strict OpenAI endpoint gets
    /// nothing.
    pub disable_thinking: bool,
    /// Cap on generated tokens (Ollama `options.num_predict`, OpenAI-shaped
    /// `max_tokens`). `None` leaves the server's own default.
    pub max_output_tokens: Option<u32>,
}

impl ChatRequest {
    pub fn new(model: impl Into<String>, messages: Vec<ChatTurn>) -> Self {
        Self {
            model: model.into(),
            messages,
            tools: Vec::new(),
            tool_choice: None,
            response_format: None,
            json_schema: None,
            disable_thinking: false,
            max_output_tokens: None,
        }
    }

    /// Refuses a request carrying `tool_choice` or `response_format`, for a provider
    /// that does not translate them: dropping either would answer a different question.
    pub(crate) fn refuse_openai_options(&self, provider: &str) -> Result<()> {
        if self.tool_choice.is_some() || self.response_format.is_some() {
            return Err(anyhow::anyhow!(
                "{provider} does not take tool_choice or response_format from this executor"
            ));
        }
        Ok(())
    }

    pub fn with_tools(mut self, tools: Vec<ToolSpec>) -> Self {
        self.tools = tools;
        self
    }

    /// Constrain the reply to JSON matching `schema` (see [`ChatRequest::json_schema`]).
    pub fn with_json_schema(mut self, schema: Option<serde_json::Value>) -> Self {
        self.json_schema = schema;
        self
    }

    /// No thinking channel, and at most `max_output_tokens` generated
    /// (`None` leaves the server's own length). See
    /// [`ChatRequest::disable_thinking`].
    pub fn with_generation(
        mut self,
        disable_thinking: bool,
        max_output_tokens: Option<u32>,
    ) -> Self {
        self.disable_thinking = disable_thinking;
        self.max_output_tokens = max_output_tokens;
        self
    }
}

/// What a provider reported about token use.
///
/// Every field is optional because not every protocol reports it. The counts
/// this executor bills on are still estimated from character length — these
/// are the exact numbers, carried so a caller can check them and so billing
/// can move onto them later.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ChatUsage {
    pub input_tokens: Option<u64>,
    pub output_tokens: Option<u64>,
    /// Tokens served from the prompt cache. Zero means the breakpoint did not
    /// land, which is otherwise invisible: caching fails silently and the only
    /// symptom is a larger bill.
    pub cache_read_tokens: Option<u64>,
    /// Tokens written to the cache on this call.
    pub cache_write_tokens: Option<u64>,
}

/// What a provider answered.
#[derive(Debug, Clone, Default)]
pub struct ChatReply {
    pub text: String,
    /// Tool calls the model wants dispatched. Always empty from a provider
    /// without native tool support — there, calls are recovered from `text` by
    /// the caller that rendered the tools in.
    pub tool_calls: Vec<ToolCall>,
    /// What the provider reported about token use. Empty when it reported
    /// nothing.
    pub usage: ChatUsage,
    /// Why generation stopped, when the provider said. `"length"` means the
    /// reply was cut at the output cap or the window. Absent when it did not say.
    pub stop_reason: Option<String>,
}

/// A remote chat endpoint.
///
/// One instance per configured model, built once when the model loads and called
/// concurrently for every prompt on it — so an implementation may hold a
/// connection pool, but must not hold per-request state.
#[cfg_attr(not(target_arch = "wasm32"), async_trait::async_trait)]
#[cfg_attr(target_arch = "wasm32", async_trait::async_trait(?Send))]
pub trait RemoteChat: Send + Sync {
    /// Whether tools can be handed to this provider as structured
    /// definitions, and calls read back as structured blocks.
    ///
    /// False — the default — means the caller must render tool definitions
    /// into the prompt and recover calls by parsing the reply text, which is
    /// the uniform path in `openai_compat::harness_bridge` and works against
    /// any model at all. True is strictly better where it is available: the
    /// model is handed a schema instead of a description of one, and the calls
    /// come back as data rather than as text that happens to look like data.
    ///
    /// It is a fact about *this implementation*, not about the protocol it
    /// speaks. Read a `false` as "this client does not pass tools as data",
    /// never as "this protocol cannot".
    ///
    /// Answering it wrongly is the one way a provider can break a caller: a
    /// `true` from a client that then drops `ChatRequest::tools` hands the
    /// model no tools, and the empty `tool_calls` that comes back reads as
    /// "done" on the first turn. So a client answering `false` must refuse a
    /// request carrying tools rather than ignore them.
    fn supports_native_tools(&self) -> bool {
        false
    }

    /// Send a conversation, get the assistant's reply.
    async fn chat(&self, request: ChatRequest) -> Result<ChatReply>;

    /// The same, pushing each piece of text through `tokens` as it arrives.
    ///
    /// The default answers the whole reply as one chunk, which is what the
    /// non-streaming providers have always done: an SSE consumer still sees
    /// the streaming protocol, it just sees one delta. Override it where the
    /// upstream can genuinely stream, and the caller gets text as the model
    /// writes it with no change on its side.
    ///
    /// The returned [`ChatReply`] always carries the complete text whether or
    /// not it streamed, because the caller bills on it.
    ///
    /// Tools are *not* promised here, even on a provider whose
    /// [`Self::supports_native_tools`] is true: reading structured calls out of
    /// a stream means reassembling them from partial JSON, which only the
    /// OpenAI-shaped client does. An implementation that cannot must answer a
    /// request carrying tools with an error rather than a reply with none —
    /// an empty `tool_calls` is indistinguishable from a model that chose not
    /// to call anything.
    async fn chat_stream(
        &self,
        request: ChatRequest,
        tokens: mpsc::UnboundedSender<String>,
    ) -> Result<ChatReply> {
        let reply = self.chat(request).await?;
        let _ = tokens.send(reply.text.clone());
        Ok(reply)
    }

    /// The context window in tokens this client puts `model`'s requests out
    /// at — the value the request itself is sent with, when the client
    /// resolves one. `None` (the default) means the client keeps no window
    /// of its own: the endpoint's configured `max_num_ctx`, where set, is
    /// the only hint there is.
    ///
    /// `OllamaChat` answers the `num_ctx` the request is sent with —
    /// `min(context_length from `/api/show`, the endpoint's cap)`, its own
    /// 2,048 fallback when the model's metadata cannot be read at all —
    /// which can sit far under the configured ceiling. A request budget
    /// sized from that ceiling alone can then exceed the window the model
    /// actually runs.
    async fn context_window_tokens(&self, model: &str) -> Option<u32> {
        let _ = model;
        None
    }

    /// The window `chat` sends when [`Self::context_window_tokens`]'s
    /// resolution cannot happen — its failure fallback, so a caller whose
    /// probe timed out still budgets for the request the model would get.
    /// `None` for a client with no resolution of its own.
    ///
    /// `OllamaChat`'s is the same `num_ctx` `resolve_num_ctx` falls back
    /// to on any `/api/show` failure.
    fn context_window_fallback_tokens(&self) -> Option<u32> {
        None
    }

    /// The HTTP timeout this client was built with.
    ///
    /// A stream sees only this timer. `within_endpoint_limits` does not time a
    /// stream out. The default is [`http::CHAT_REQUEST_TIMEOUT`] (600 s), which
    /// is what Anthropic and Ollama use. An OpenAI-protocol client reports the
    /// bound [`chat_client`] passed in.
    fn client_timeout(&self) -> std::time::Duration {
        http::CHAT_REQUEST_TIMEOUT
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::EndpointKind;

    fn url(s: &str) -> url::Url {
        url::Url::parse(s).expect("test URL parses")
    }

    #[test]
    fn the_two_answers_about_native_tools_agree() {
        // `api_type_supports_native_tools` decides how the harness renders
        // tools; the trait method describes the built client. If they ever
        // disagree, a model is handed tools its provider will not send, or
        // has them injected into a prompt when it could have had the real
        // thing.
        use crate::types::ModelApiType;
        let base = url("https://example.test");

        for api_type in [
            ModelApiType::OpenAi,
            ModelApiType::Anthropic,
            ModelApiType::Ollama,
        ] {
            let client: Box<dyn RemoteChat> = match api_type {
                ModelApiType::OpenAi => Box::new(openai::OpenAiChat::new(
                    "k",
                    base.clone(),
                    crate::types::EndpointKind::OpenAi,
                )),
                ModelApiType::Anthropic => {
                    Box::new(anthropic::AnthropicChat::new("k", base.clone()))
                }
                ModelApiType::Ollama => Box::new(ollama::OllamaChat::new("", base.clone(), None)),
            };
            assert_eq!(
                api_type_supports_native_tools(&api_type),
                client.supports_native_tools(),
                "disagreement for {api_type:?}"
            );
        }
    }

    /// Every kind whose chat client is the OpenAI one.
    fn openai_protocol_kinds() -> [EndpointKind; 5] {
        [
            EndpointKind::LlamaServer,
            EndpointKind::Vllm,
            EndpointKind::OpenAi,
            EndpointKind::OpenAiAudio,
            EndpointKind::OpenAiCompatible,
        ]
    }

    fn endpoint_with_timeout(kind: EndpointKind, timeout: Option<u32>) -> crate::types::Endpoint {
        let mut endpoint =
            crate::types::Endpoint::for_test("e", kind, "https://example.test/v1", "");
        endpoint.request_timeout_secs = timeout;
        endpoint
    }

    fn timeout_of(endpoint: &crate::types::Endpoint) -> std::time::Duration {
        // The value the factory must use. The tests compare the built client to
        // this, so a second copy of the rule cannot pass.
        crate::ai_service::endpoints::request_timeout(endpoint, http::CHAT_REQUEST_TIMEOUT)
    }

    // A configured `request_timeout_secs` is the OpenAI chat client's bound.
    #[test]
    fn an_openai_chat_client_uses_a_configured_request_timeout() {
        for kind in openai_protocol_kinds() {
            let endpoint = endpoint_with_timeout(kind, Some(42));
            let client = chat_client(&endpoint).unwrap();
            assert_eq!(client.client_timeout(), timeout_of(&endpoint), "{kind:?}");
            assert_eq!(
                client.client_timeout(),
                std::time::Duration::from_secs(42),
                "{kind:?}"
            );
        }
    }

    // Unset: the route default, 600 s. Same helper as the configured case.
    #[test]
    fn an_openai_chat_client_uses_the_default_when_the_request_timeout_is_unset() {
        for kind in openai_protocol_kinds() {
            let endpoint = endpoint_with_timeout(kind, None);
            let client = chat_client(&endpoint).unwrap();
            assert_eq!(
                timeout_of(&endpoint),
                http::CHAT_REQUEST_TIMEOUT,
                "{kind:?}"
            );
            assert_eq!(client.client_timeout(), timeout_of(&endpoint), "{kind:?}");
        }
    }

    // Before c2721424f the client always waited 600 s, so 900 s was capped.
    #[test]
    fn an_openai_chat_client_keeps_a_request_timeout_over_600_seconds() {
        for kind in openai_protocol_kinds() {
            let endpoint = endpoint_with_timeout(kind, Some(900));
            let client = chat_client(&endpoint).unwrap();
            assert_eq!(
                timeout_of(&endpoint),
                std::time::Duration::from_secs(900),
                "{kind:?}"
            );
            assert_eq!(client.client_timeout(), timeout_of(&endpoint), "{kind:?}");
        }
    }
}
