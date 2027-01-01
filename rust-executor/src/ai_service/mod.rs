pub(crate) use self::error::AIServiceError;
use crate::types::RequestContext;
use crate::types::{AITask, AITaskInput, Endpoint, Model, ModelInput, ModelType};
use anyhow::{anyhow, Context};
use deno_core::error::AnyError;
use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::{mpsc, oneshot, Mutex};
use tokio::time::sleep;

use std::future::Future;
use std::pin::Pin;

pub mod endpoints;
mod error;
pub mod harness;
mod llm_ready;
pub mod local;
pub mod providers;
pub(crate) mod transcription;
#[cfg(test)]
mod transcription_e2e;
#[cfg(test)]
mod utterance_queue_tests;
use log::error;
use providers::{ChatReply, ChatRequest, ChatTurn, RemoteChat, ToolSpec};

pub type Result<T> = std::result::Result<T, AnyError>;

/// Result of an LLM prompt call, with token counts for billing (estimated, chars/4).
#[derive(Debug, Clone)]
pub struct PromptResult {
    pub text: String,
    pub prompt_tokens: usize,
    pub completion_tokens: usize,
    pub model_id: String,
    /// Why generation stopped, when the provider said. `"length"` means the
    /// reply was cut at the output cap or the window.
    pub stop_reason: Option<String>,
}

/// Result of an embedding call, with token count for billing.
pub struct EmbedResult {
    pub embeddings: Vec<f32>,
    pub token_count: usize,
}

/// The vectors of a batch, in input order, and the input tokens billed for it: the
/// upstream's count when it reports one, else the estimate.
pub struct EmbedBatch {
    pub vectors: Vec<Vec<f32>>,
    pub token_count: usize,
}

/// Rough token count estimation (~4 chars per token for English text), for the paths that
/// bill without an upstream count.
///
/// Materially off for non-English scripts (CJK, Arabic, Hindi tend to ~1 token/char, so
/// billing under-estimates ~4×), code/JSON (~2 chars/token) and repetitive text (BPE
/// compresses well: over-estimated). `/v1` bills from the upstream's `usage` instead.
///
/// `pub(crate)` so `api::openai_compat::tests` can lock in the current
/// formula and catch accidental changes.
pub(crate) fn estimate_token_count(text: &str) -> usize {
    let chars = text.chars().count();
    chars.div_ceil(4)
}

/// At least 10% above a chars/4 estimate, rounded up.
///
/// A llama-server `/tokenize` of a staging interpretation prompt was 76,870
/// tokens against an estimate of 70,206. Ceil(70,206 × 1.1) is 77,227, above
/// that measurement, so the window check refuses a prompt the raw estimate
/// would send. Billing stays on [`estimate_token_count`]; only the
/// interpretation budget uses this.
pub(crate) fn interpretation_budget_tokens(estimated: usize) -> usize {
    estimated.saturating_mul(11).saturating_add(9) / 10
}

/// Estimated bytes one context token occupies once a chat request is
/// rendered: serialized message JSON is denser than the prose
/// [`estimate_token_count`] bills at (~4 chars/token) — tools, argument
/// objects and the message envelope run closer to three.
const CONTEXT_BYTES_PER_TOKEN: usize = 3;

/// [`AIService::context_budget_bytes`] when the model's context window is
/// not configured: ~64 KB of message list, inside every window the
/// executor's endpoints are run at.
const DEFAULT_CONTEXT_BUDGET_BYTES: usize = 64 * 1024;

/// The bounds [`AIService::tool_result_max_bytes`] clamps one result to: a
/// small window cannot starve a result to uselessness and a large one
/// cannot unbound it.
const TOOL_RESULT_CLAMP_MIN: usize = 4 * 1024;
const TOOL_RESULT_CLAMP_MAX: usize = 64 * 1024;

/// The room a result cap leaves in the request the result joins: the
/// `tool` message's own JSON envelope plus the rest of a minimal request —
/// the system prompt and the question it answers. A cap that reached the
/// whole budget would let a result through that only fits alone, and the
/// trim could then only elide it where a truncated copy would have fit.
const TOOL_RESULT_OVERHEAD_BYTES: usize = 512;

const fn clamp_tool_result_bytes(bytes: usize) -> usize {
    if bytes < TOOL_RESULT_CLAMP_MIN {
        TOOL_RESULT_CLAMP_MIN
    } else if bytes > TOOL_RESULT_CLAMP_MAX {
        TOOL_RESULT_CLAMP_MAX
    } else {
        bytes
    }
}

/// [`AIService::tool_result_max_bytes`] when the model's context window is
/// not configured — also [`crate::ai_service::harness::HarnessConfig`]'s
/// default cap, so a caller with no model context at hand sizes a result
/// exactly as the formula's unknown-window branch does.
pub const DEFAULT_TOOL_RESULT_MAX_BYTES: usize =
    clamp_tool_result_bytes(DEFAULT_CONTEXT_BUDGET_BYTES / 4);

/// Truncate LLM prompt/response text for debug logging. LOGGING.md: debug
/// level carries "prompt/response bodies (truncated)" — long enough to
/// actually debug what the model was asked / returned, bounded so a huge
/// interpretation prompt doesn't flood the log file. Char-boundary safe.
const LOG_TEXT_PREVIEW_CHARS: usize = 2000;

pub(crate) fn truncate_for_log(text: &str) -> String {
    let total = text.chars().count();
    if total <= LOG_TEXT_PREVIEW_CHARS {
        return text.to_string();
    }
    let head: String = text.chars().take(LOG_TEXT_PREVIEW_CHARS).collect();
    format!("{head}… [+{} more chars]", total - LOG_TEXT_PREVIEW_CHARS)
}

pub(crate) static TRANSCRIPTION_TIMEOUT_SECS: u64 = 30; // 30 seconds (was 2 minutes)
static TRANSCRIPTION_CHECK_INTERVAL_SECS: u64 = 5; // 5 seconds (was 10)

lazy_static! {
    static ref AI_SERVICE: Arc<Mutex<Option<AIService>>> = Arc::new(Mutex::new(None));
}

/// An open transcription stream. Removing it from the map closes it: its sender drops, and
/// its worker ([`transcription::RemoteStream`]) ends once it has answered the utterances
/// fed before.
struct TranscriptionSession {
    /// At most [`transcription::MAX_WAITING_UTTERANCES`] utterances wait here. One more
    /// can be in the worker. A further one is refused. That is not eight in flight in total.
    utterances: mpsc::Sender<transcription::Utterance>,
    /// The model the stream transcribes with: a reload of it closes the stream, whose
    /// worker holds the endpoint's URL and key as they were.
    model_id: String,
    /// When the stream was last fed, or last answered an utterance.
    last_activity: Arc<Mutex<tokio::time::Instant>>,
    /// The utterances fed and not answered yet. A stream waiting for its upstream is not
    /// idle, however long the upstream takes.
    in_flight: Arc<std::sync::atomic::AtomicUsize>,
    /// The stream's text, for `/v1/realtime`.
    text_broadcast_tx: tokio::sync::broadcast::Sender<String>,
    /// The managed agent that opened the stream, by DID: it pays, and only it reaches the
    /// stream. `None`: the main agent.
    agent_did: Option<String>,
    /// The worker. Dropping the session detaches it. Tests abort it.
    #[cfg(test)]
    worker: Option<tokio::task::JoinHandle<()>>,
}

/// An utterance the service did not queue. The caller still owns `samples`.
pub(crate) struct RejectedUtterance {
    pub samples: Vec<f32>,
    pub error: anyhow::Error,
}

type TranscriptionStreams = Arc<Mutex<HashMap<String, TranscriptionSession>>>;

/// One utterance of a stream in flight, for as long as it lives: until its feed has its
/// answer, or is dropped (its caller went away). Its end counts as activity, so a stream's
/// idle time starts at its last answer.
struct InFlight {
    count: Arc<std::sync::atomic::AtomicUsize>,
    last_activity: Arc<Mutex<tokio::time::Instant>>,
}

impl InFlight {
    fn count(stream: &TranscriptionSession) -> Self {
        stream
            .in_flight
            .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        InFlight {
            count: stream.in_flight.clone(),
            last_activity: stream.last_activity.clone(),
        }
    }
}

impl Drop for InFlight {
    fn drop(&mut self) {
        // Before the count drops, so the reaper cannot see the stream idle in between. When
        // the reaper holds the lock, it sees the count above zero and keeps the stream.
        if let Ok(mut last_activity) = self.last_activity.try_lock() {
            *last_activity = tokio::time::Instant::now();
        }
        self.count.fetch_sub(1, std::sync::atomic::Ordering::SeqCst);
    }
}

/// What a feed answers, once its utterance is transcribed.
pub type FeedAnswer = Pin<Box<dyn Future<Output = Result<()>> + Send>>;

#[cfg(test)]
impl TranscriptionSession {
    /// A session of `owner`, and the queue its worker would read.
    fn for_test(owner: Option<&str>) -> (Self, mpsc::Receiver<transcription::Utterance>) {
        let (utterances, queue) = mpsc::channel(transcription::MAX_WAITING_UTTERANCES);
        let (text_broadcast_tx, _) = tokio::sync::broadcast::channel(1);
        let session = TranscriptionSession {
            utterances,
            model_id: "m".into(),
            last_activity: Arc::new(Mutex::new(tokio::time::Instant::now())),
            in_flight: Default::default(),
            text_broadcast_tx,
            agent_did: owner.map(str::to_string),
            worker: None,
        };
        (session, queue)
    }
}

/// The model id that names a type's default model: in tasks (LLM), `ai.embed` and
/// `ai.transcriptionOpen`.
pub const DEFAULT_MODEL: &str = "default";

/// Every model the service runs is an upstream model on an endpoint: a client of the
/// endpoint per model, held in a map by model id. A client is `Send + Sync` and takes
/// concurrent requests; an endpoint's `max_concurrent` caps them.
#[derive(Clone)]
pub struct AIService {
    /// The chat client of each LLM, keyed by model id.
    llms: Arc<Mutex<HashMap<String, ChatModel>>>,
    /// The embedding client of each embedding model, keyed by model id.
    embedders: Arc<Mutex<HashMap<String, Embedder>>>,
    transcription_streams: TranscriptionStreams,
    /// True once the models of the database have their clients ([`AIService::load`] at
    /// start). Local AI's autostart waits for it: a load after the runtimes register would
    /// put back the clients of the endpoint settings from before.
    loaded: Arc<tokio::sync::watch::Sender<bool>>,
    /// Bumped whenever the default LLM may have become ready
    /// ([`Self::watch_llm_readiness`]).
    llm_readiness: Arc<tokio::sync::watch::Sender<u64>>,
}

/// What prompts one LLM: the client of its endpoint, and the id the endpoint knows the
/// model by.
#[derive(Clone)]
struct ChatModel {
    client: Arc<dyn RemoteChat>,
    remote_model: String,
    endpoint: Arc<Endpoint>,
}

impl ChatModel {
    fn new(model: &Model, endpoint: Endpoint) -> Result<Self> {
        Ok(ChatModel {
            client: Arc::from(providers::chat_client(&endpoint)?),
            remote_model: model.remote_model.clone(),
            endpoint: Arc::new(endpoint),
        })
    }

    /// One completion of `turns`, with `tools` as definitions and the reply constrained to
    /// `json_schema` when given ([`ChatRequest::json_schema`]), within the endpoint's limits
    /// ([`within_endpoint_limits`]).
    async fn chat(
        &self,
        turns: Vec<ChatTurn>,
        tools: Vec<ToolSpec>,
        json_schema: Option<serde_json::Value>,
        generation: Option<(bool, Option<u32>)>,
    ) -> Result<ChatReply> {
        let mut request = ChatRequest::new(self.remote_model.clone(), turns)
            .with_tools(tools)
            .with_json_schema(json_schema);
        if let Some((disable_thinking, max_output_tokens)) = generation {
            request = request.with_generation(disable_thinking, max_output_tokens);
        }
        let reply = within_endpoint_limits(&self.endpoint, false, self.client.chat(request)).await;
        self.after(reply)
    }

    /// [`Self::chat`] with the text sent to `tokens` as the model writes it (in one chunk
    /// from a provider that does not stream).
    async fn chat_stream(
        &self,
        turns: Vec<ChatTurn>,
        tokens: mpsc::UnboundedSender<String>,
    ) -> Result<ChatReply> {
        let request = ChatRequest::new(self.remote_model.clone(), turns);
        let reply = within_endpoint_limits(
            &self.endpoint,
            true,
            self.client.chat_stream(request, tokens),
        )
        .await;
        self.after(reply)
    }

    /// `reply`, once a failure is acted on (`endpoints::after_failed_request`).
    fn after(&self, reply: Result<ChatReply>) -> Result<ChatReply> {
        reply.inspect_err(|e| {
            endpoints::after_failed_request(&self.endpoint.id, &self.remote_model, e)
        })
    }
}

/// What embeds for one embedding model: the client of its endpoint, and the id the
/// endpoint knows the model by.
#[derive(Clone)]
struct Embedder {
    client: Arc<dyn providers::embed::RemoteEmbed>,
    remote_model: String,
    endpoint: Arc<Endpoint>,
}

/// Every part of one turn that reaches the wire.
///
/// A turn is not only its text. An assistant turn that called something also
/// carries the call's id, name and arguments, and a tool result carries the id
/// it answers. The Anthropic provider serialises all of that into content
/// blocks, so the caller pays for it.
///
/// It compounds. Tool definitions are sent once per request, but the calls in
/// the history are resent on every turn of an agentic loop, and their arguments
/// are the payload rather than a label — a schema patch, a query, a document.
/// Counting only `content` under-bills a long tool conversation by more than it
/// under-bills a short one.
fn estimate_turn_tokens(turn: &ChatTurn) -> usize {
    let calls: usize = turn
        .tool_calls
        .iter()
        .map(|call| {
            estimate_token_count(&call.id)
                + estimate_token_count(&call.name)
                + estimate_token_count(&call.arguments.to_string())
        })
        .sum();

    let answered_call = turn
        .tool_result_for
        .as_deref()
        .map(estimate_token_count)
        .unwrap_or(0);

    estimate_token_count(&turn.content) + calls + answered_call
}

/// Estimated completion tokens for a reply that may carry tool calls.
///
/// A call is output the model generated and the caller pays for, so its name
/// and arguments count alongside the text. Its id does not: the provider
/// assigns it, and the model never generates it. `estimate_turn_tokens` does
/// count the id when the call is sent back, because then it is input.
fn estimate_reply_tokens(reply: &ChatReply) -> usize {
    let calls: usize = reply
        .tool_calls
        .iter()
        .map(|call| {
            estimate_token_count(&call.name) + estimate_token_count(&call.arguments.to_string())
        })
        .sum();

    estimate_token_count(&reply.text) + calls
}

/// One remote chat call of a model under the limits the operator set on its `endpoint`: a
/// slot by `max_concurrent`, shared with the calls `/v1` forwards, and for an answer that
/// is not a stream, `request_timeout_secs` (default [`CHAT_TIMEOUT`], 600 s), the wait for
/// the slot included. A stream gets the slot but no timeout here: its wait for the slot is
/// not bounded, and its call has only the provider client's own bound.
async fn within_endpoint_limits<T>(
    endpoint: &Endpoint,
    stream: bool,
    call: impl Future<Output = Result<T>>,
) -> Result<T> {
    let limited = async {
        let _slot = endpoints::request_slot(endpoint).await;
        call.await
    };
    if stream {
        return limited.await;
    }
    let timeout = endpoints::request_timeout(endpoint, CHAT_TIMEOUT);
    tokio::time::timeout(timeout, limited).await.map_err(|_| {
        anyhow::Error::from(providers::http::UpstreamUnreachable {
            url: endpoint.base_url.to_string(),
            timed_out: true,
            detail: format!("no answer within {}s", timeout.as_secs()),
        })
    })?
}

/// How long a remote chat answer of a model worker may take unless its endpoint sets
/// `request_timeout_secs`: what the provider clients allow, as a long prompt on a local
/// model can take minutes.
const CHAT_TIMEOUT: std::time::Duration = providers::http::CHAT_REQUEST_TIMEOUT;

/// The turn list for a task-shaped prompt: the task's system prompt, its
/// examples as alternating user/assistant turns, then the live prompt.
fn turns_for_task(task: &AITask, prompt: String) -> Vec<ChatTurn> {
    turns_for(&task.system_prompt, &task.prompt_examples, prompt)
}

/// Tokens each message adds beyond its text once rendered: role markers and the chat template.
const MESSAGE_OVERHEAD_TOKENS: usize = 8;
/// What the template adds once per request (the generation prompt).
const REQUEST_OVERHEAD_TOKENS: usize = 16;

/// The estimated input tokens of a whole conversation: every turn's text
/// ([`estimate_token_count`]) plus the per-message and per-request template overhead.
fn estimate_turns_tokens(turns: &[ChatTurn]) -> usize {
    REQUEST_OVERHEAD_TOKENS
        + turns
            .iter()
            .map(|turn| estimate_token_count(&turn.content) + MESSAGE_OVERHEAD_TOKENS)
            .sum::<usize>()
}

/// The estimated input tokens of `prompt` sent on `task`: its system prompt and
/// examples included, counted as [`AIService::prompt_interpretation_pass`] counts them.
pub(crate) fn estimate_task_prompt_tokens(task: &AITask, prompt: &str) -> usize {
    estimate_turns_tokens(&turns_for_task(task, prompt.to_string()))
}

/// A reasoning reply that did not produce a usable answer: nothing came back,
/// or the provider cut it at the output cap / window.
fn interpretation_reply_needs_no_thinking(result: &PromptResult) -> bool {
    result.text.trim().is_empty() || result.stop_reason.as_deref() == Some("length")
}

/// Chars of model output kept on a suspect-reply warn line.
const SUSPECT_REPLY_LOG_CHARS: usize = 200;

/// Warn line for an interpretation reply that came back empty or as at most
/// one token. `text` is debug-quoted and cut at [`SUSPECT_REPLY_LOG_CHARS`],
/// so `""` and `"\n"` stay visible and the line holds no further model output.
/// `attempt` is 1 for the thinking-on call and 2 for the thinking-off call.
fn suspect_reply_log_line(task_id: &str, attempt: u32, text: &str, tokens_out: usize) -> String {
    let total = text.chars().count();
    let capped: String = text.chars().take(SUSPECT_REPLY_LOG_CHARS).collect();
    if total > SUSPECT_REPLY_LOG_CHARS {
        format!(
            "interpretation: suspect reply task_id={task_id} attempt={attempt} tokens_out={tokens_out} text={capped:?} [+{} more chars]",
            total - SUSPECT_REPLY_LOG_CHARS
        )
    } else {
        format!(
            "interpretation: suspect reply task_id={task_id} attempt={attempt} tokens_out={tokens_out} text={capped:?}"
        )
    }
}

fn log_suspect_reply(task_id: &str, attempt: u32, result: &PromptResult) {
    if result.text.is_empty() || result.completion_tokens <= 1 {
        log::warn!(
            "{}",
            suspect_reply_log_line(task_id, attempt, &result.text, result.completion_tokens)
        );
    }
}

/// The local window check refused the prompt. A split matches this error.
/// A sentence that merely contains the same words is not this error.
#[derive(Debug)]
pub(crate) struct ContextBudgetExceeded {
    pub prompt_tokens: usize,
    pub window: usize,
    pub room: usize,
    pub min_output: usize,
}

impl std::fmt::Display for ContextBudgetExceeded {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "context budget: the prompt is about {} tokens and the model's window is {}, leaving {}, under the {} an answer needs. Shorten the input or raise the endpoint's max_num_ctx.",
            self.prompt_tokens, self.window, self.room, self.min_output
        )
    }
}

impl std::error::Error for ContextBudgetExceeded {}

fn is_local_context_budget(error: &anyhow::Error) -> bool {
    error
        .chain()
        .any(|cause| cause.is::<ContextBudgetExceeded>())
}

/// The server refused the request because it did not fit the context window.
/// Our own pre-flight budget error is not that: retrying it cannot help.
fn context_was_exceeded(error: &anyhow::Error) -> bool {
    if is_local_context_budget(error) {
        return false;
    }
    let text = error.to_string().to_ascii_lowercase();
    if text.contains("context budget:") {
        return false;
    }
    // Go servers (Ollama among them) report a timeout as "context deadline
    // exceeded". That is a transient failure, not a window overflow.
    if text.contains("deadline") {
        return false;
    }
    let about_context = text.contains("context") || text.contains("n_ctx");
    let over = text.contains("exceed") || text.contains("too long") || text.contains("too large");
    about_context && over
}

/// The prompt will not fit the model window: the budget check said so, or the
/// server refused it as a context overflow. A transport failure is not this.
/// The whole error chain counts, so a wrapped `AIService::prompt failed`
/// still matches. A lookalike sentence does not.
pub(crate) fn prompt_does_not_fit(error: &anyhow::Error) -> bool {
    if is_local_context_budget(error) {
        return true;
    }
    // A server answer is judged by its status and body only: the URL and the
    // wrapping messages can hold "context" or "exceeded" by chance. A rate
    // limit clears with time, so it never retires a source.
    if let Some(answered) = error
        .chain()
        .find_map(|cause| cause.downcast_ref::<providers::http::UpstreamStatus>())
    {
        if answered.status == reqwest::StatusCode::TOO_MANY_REQUESTS {
            return false;
        }
        return context_was_exceeded(&anyhow::anyhow!("{}", answered.body));
    }
    let text = format!("{error:#}").to_ascii_lowercase();
    context_was_exceeded(&anyhow::anyhow!("{text}"))
}

/// A system prompt, its examples as alternating user/assistant turns, then `prompt`.
fn turns_for(
    system_prompt: &str,
    examples: &[crate::types::AIPromptExamples],
    prompt: String,
) -> Vec<ChatTurn> {
    let mut turns = Vec::with_capacity(2 + examples.len() * 2);
    turns.push(ChatTurn::system(system_prompt.to_string()));
    for example in examples {
        turns.push(ChatTurn::user(example.input.clone()));
        turns.push(ChatTurn::assistant(example.output.clone()));
    }
    turns.push(ChatTurn::user(prompt));
    turns
}

/// The owner of a new transcription stream: the managed agent's DID (billing, ownership;
/// `None` for the main agent) and the DID of the agent the caller acts as (event filtering).
/// A caller whose agent does not resolve owns nothing and opens no stream: text without an
/// owner DID would reach every session.
fn transcription_stream_owner(
    context: crate::agent::AgentContext,
) -> Result<(Option<String>, String)> {
    if let Some(managed) = context.managed_did() {
        crate::agent::AgentService::wallet_key_for_did(managed)?;
    }
    let did = crate::agent::did_for_context(&context)?;
    Ok((context.managed_did().map(str::to_string), did))
}

impl AIService {
    pub fn new() -> Result<Self> {
        let mut service = Self::empty();
        service.loaded = Arc::new(tokio::sync::watch::channel(false).0);

        let clone = service.clone();
        tokio::spawn(async move {
            if let Err(e) = clone.load().await {
                error!("AIService error while loading models: {:?}", e);
            }
            clone.loaded.send_replace(true);
        });

        service.start_stream_reaper();
        Ok(service)
    }

    /// A service with no models, no streams and no background tasks.
    pub(crate) fn empty() -> Self {
        AIService {
            llms: Arc::new(Mutex::new(HashMap::new())),
            embedders: Arc::new(Mutex::new(HashMap::new())),
            transcription_streams: Arc::new(Mutex::new(HashMap::new())),
            // Nothing to load.
            loaded: Arc::new(tokio::sync::watch::channel(true).0),
            llm_readiness: Arc::new(tokio::sync::watch::Sender::new(0)),
        }
    }

    /// Returns when the start's load of the database's models has finished (at once for a
    /// service that has none to load).
    pub async fn wait_loaded(&self) {
        let _ = self.loaded.subscribe().wait_for(|loaded| *loaded).await;
    }

    /// Close the streams nobody fed for [`TRANSCRIPTION_TIMEOUT_SECS`], every
    /// [`TRANSCRIPTION_CHECK_INTERVAL_SECS`], for as long as the service lives.
    ///
    /// The task holds the stream map weakly: it ends when the last service holding the map
    /// is gone, which for the global instance is never. A clone being dropped (one per
    /// `global_instance()` call) does not end it.
    fn start_stream_reaper(&self) {
        let streams = Arc::downgrade(&self.transcription_streams);
        tokio::spawn(async move {
            loop {
                sleep(Duration::from_secs(TRANSCRIPTION_CHECK_INTERVAL_SECS)).await;
                let Some(streams) = streams.upgrade() else {
                    log::info!("Transcription stream reaper stopped: the service is gone");
                    return;
                };
                Self::close_idle_streams(&streams).await;
            }
        });
    }

    async fn close_idle_streams(streams: &TranscriptionStreams) {
        let mut map_lock = streams.lock().await;
        let mut idle = Vec::new();
        for (id, stream) in map_lock.iter() {
            if stream.in_flight.load(std::sync::atomic::Ordering::SeqCst) == 0
                && stream.last_activity.lock().await.elapsed()
                    > Duration::from_secs(TRANSCRIPTION_TIMEOUT_SECS)
            {
                idle.push(id.clone());
            }
        }
        for id in idle {
            map_lock.remove(&id);
            log::info!("Transcription stream {id} closed: idle");
        }
    }

    /// Build the client of every model in the database. A fresh executor has none, and
    /// loads none: AI features answer that no model is configured until the operator adds
    /// one. A model whose client does not build logs why and stays without one.
    pub async fn load(&self) -> Result<()> {
        let models = crate::db_backend::db_backend().get_models()?;
        for model in models {
            if let Err(e) = self.init_model(&model).await {
                error!(
                    "AI model {:?} ({}) did not load: {e:#}",
                    model.name, model.id
                );
            }
        }
        Ok(())
    }

    /// Build `model`'s client from its endpoint, replacing the one it had. Transcription
    /// streams and speech requests build theirs per stream and per request: nothing to hold.
    async fn init_model(&self, model: &Model) -> Result<()> {
        self.drop_clients(&model.id).await;
        let endpoint = crate::db_backend::db_backend()
            .get_endpoint(&model.endpoint_id)?
            .ok_or_else(|| anyhow!("The endpoint of model {:?} is gone", model.name))?;
        match model.model_type {
            ModelType::Llm => {
                let chat = ChatModel::new(model, endpoint)?;
                self.llms.lock().await.insert(model.id.clone(), chat);
                self.note_llm_readiness();
            }
            ModelType::Embedding => {
                let embedder = Embedder {
                    client: Arc::from(providers::embed::embed_client(&endpoint)?),
                    remote_model: model.remote_model.clone(),
                    endpoint: Arc::new(endpoint),
                };
                self.embedders
                    .lock()
                    .await
                    .insert(model.id.clone(), embedder);
            }
            // Nothing to hold, but the endpoint must serve it: a stream on it is refused.
            ModelType::Transcription => {
                providers::audio::require_transcription(&endpoint)?;
                providers::audio::OpenAiTranscribe::for_endpoint(&endpoint)?;
            }
            ModelType::Speech => {}
        }
        Ok(())
    }

    /// Build the client of the stored model `model_id` when `clients` has none. The start's
    /// load builds them in a spawned task: a call that comes before it got to the model
    /// builds that one itself rather than finding it not loaded. A model that is not stored,
    /// or whose client does not build, stays without one: the caller says so.
    async fn load_if_missing<C>(&self, model_id: &str, clients: &Mutex<HashMap<String, C>>) {
        if clients.lock().await.contains_key(model_id) {
            return;
        }
        let Ok(Some(model)) = crate::db_backend::db_backend().get_model(model_id.to_string())
        else {
            return;
        };
        if let Err(e) = self.init_model(&model).await {
            error!(
                "AI model {:?} ({}) did not load: {e:#}",
                model.name, model.id
            );
        }
    }

    /// Forget the clients of model `model_id`, whatever its type was.
    async fn drop_clients(&self, model_id: &str) {
        self.llms.lock().await.remove(model_id);
        self.embedders.lock().await.remove(model_id);
    }

    /// Add a model and build its client. A model its endpoint cannot serve (a transcription
    /// model on Ollama, an embedding model on Anthropic) is refused before it is written, so
    /// the endpoint does not gain the capability either.
    pub async fn add_model(&self, input: ModelInput) -> Result<String> {
        Self::check_endpoint_serves(&input)?;
        let db = crate::db_backend::db_backend();
        let model = db
            .add_model(&input)
            .and_then(|id| db.get_model(id))?
            .ok_or_else(|| anyhow!("The model just added is gone"))?;
        if let Err(e) = self.init_model(&model).await {
            db.remove_model(&model.id)?;
            return Err(crate::db::InvalidModel(format!("{e:#}")).into());
        }
        Ok(model.id)
    }

    /// Refuses `input` (as an [`InvalidModel`](crate::db::InvalidModel)) when its endpoint
    /// has no route for the model's type, or would get a key over plain HTTP: the client the
    /// model needs does not build. A missing endpoint is left to the database's refusal.
    fn check_endpoint_serves(input: &ModelInput) -> Result<()> {
        let Some(endpoint) = crate::db_backend::db_backend().get_endpoint(&input.endpoint_id)?
        else {
            return Ok(());
        };
        let served = match input.model_type {
            ModelType::Llm => providers::chat_client(&endpoint).map(drop),
            ModelType::Embedding => providers::embed::embed_client(&endpoint).map(drop),
            ModelType::Transcription => {
                providers::audio::OpenAiTranscribe::for_endpoint(&endpoint).map(drop)
            }
            ModelType::Speech if endpoint.kind.protocol() == crate::types::ModelApiType::OpenAi => {
                Ok(())
            }
            ModelType::Speech => Err(anyhow!(
                "Endpoint '{}' ({:?}) serves no /v1/audio/speech",
                endpoint.name,
                endpoint.kind
            )),
        };
        served.map_err(|e| crate::db::InvalidModel(format!("Model {:?}: {e:#}", input.name)).into())
    }

    pub async fn set_default_model(&self, model_type: ModelType, model_id: String) -> Result<()> {
        // Tasks on "default" resolve it when they are prompted: nothing to move.
        crate::db_backend::db_backend().set_default_model(model_type.clone(), &model_id)?;
        if ModelType::Llm == model_type {
            self.note_llm_readiness();
        }
        Ok(())
    }

    /// Every model, as RPC results show it.
    pub fn model_views() -> Result<Vec<crate::types::ModelView>> {
        let db = crate::db_backend::db_backend();
        // Two reads: a model whose endpoint is removed in between shows without a status.
        let endpoints: HashMap<String, Endpoint> = db
            .get_endpoints()?
            .into_iter()
            .map(|e| (e.id.clone(), e))
            .collect();
        Ok(db
            .get_models()?
            .iter()
            .map(|m| m.view(endpoints.get(&m.endpoint_id)))
            .collect())
    }

    /// Model `model_id`, as RPC results show it.
    pub fn model_view(model_id: &str) -> Result<Option<crate::types::ModelView>> {
        let db = crate::db_backend::db_backend();
        let Some(model) = db.get_model(model_id.to_string())? else {
            return Ok(None);
        };
        let endpoint = db.get_endpoint(&model.endpoint_id)?;
        Ok(Some(model.view(endpoint.as_ref())))
    }

    pub async fn init_global_instance() -> Result<()> {
        let new_service = AIService::new()?;
        let mut ai_service = AI_SERVICE.lock().await;
        *ai_service = Some(new_service);
        Ok(())
    }

    pub async fn global_instance() -> Result<AIService> {
        AI_SERVICE
            .lock()
            .await
            .clone()
            .ok_or(anyhow!(AIServiceError::ServiceNotInitialized))
    }

    /// Install `service` as the global one. `None` clears it. Tests only.
    #[cfg(test)]
    pub(crate) async fn install_global_for_test(service: Option<AIService>) {
        *AI_SERVICE.lock().await = service;
    }

    // -------------------------------------
    // Tasks
    // -------------------------------------

    pub fn get_tasks() -> Result<Vec<AITask>> {
        let tasks = crate::db_backend::db_backend()
            .get_tasks()
            .map_err(|e| AIServiceError::DatabaseError(e.to_string()))?;
        Ok(tasks)
    }

    /// `agent_did` is the owning managed agent's DID; `None` makes a task of the main agent.
    /// Refused unless the task's model is a loaded LLM.
    pub async fn add_task(&self, task: AITaskInput, agent_did: Option<&str>) -> Result<AITask> {
        self.chat_model(&Self::replace_model_variables(&task.model_id)?)
            .await?;
        let task_id = crate::db_backend::db_backend()
            .add_task(
                task.name.clone(),
                task.model_id.clone(),
                task.system_prompt.clone(),
                task.prompt_examples
                    .iter()
                    .map(|p| p.clone().into())
                    .collect(),
                task.meta_data.clone(),
                agent_did,
            )
            .map_err(|e| AIServiceError::DatabaseError(e.to_string()))?;

        Ok(crate::db_backend::db_backend()
            .get_task(task_id)?
            .expect("to get task that we just created"))
    }

    fn replace_model_variables(model_id: &String) -> Result<String> {
        Ok(if model_id == "default" {
            crate::db_backend::db_backend()
                .get_default_model(ModelType::Llm)?
                .ok_or_else(|| anyhow::anyhow!("Task needs default model but no default set"))?
        } else {
            model_id.clone()
        })
    }

    /// The client of the LLM `model_id` (an id, after `default` was resolved). None is the
    /// caller's mistake (an [`InvalidModel`](crate::db::InvalidModel)): a task names a model
    /// that is not an LLM, or none.
    async fn chat_model(&self, model_id: &str) -> Result<ChatModel> {
        self.load_if_missing(model_id, &self.llms).await;
        self.llms
            .lock()
            .await
            .get(model_id)
            .cloned()
            .ok_or_else(|| {
                crate::db::InvalidModel(format!("No LLM with id '{model_id}' is loaded")).into()
            })
    }

    /// Rewrites a task. Refused unless its model is a loaded LLM.
    pub async fn update_task(&self, task: AITask) -> Result<AITask> {
        self.chat_model(&Self::replace_model_variables(&task.model_id)?)
            .await?;
        let task_id = task.task_id.clone();
        crate::db_backend::db_backend()
            .update_task(
                task.task_id,
                task.name,
                task.model_id,
                task.system_prompt,
                task.prompt_examples,
                task.meta_data,
            )
            .map_err(|e| AIServiceError::DatabaseError(e.to_string()))?;

        crate::db_backend::db_backend()
            .get_task(task_id)
            .map_err(|e| AIServiceError::DatabaseError(e.to_string()))?
            .ok_or_else(|| AIServiceError::TaskNotFound.into())
    }

    pub async fn delete_task(&self, task_id: String) -> Result<bool> {
        crate::db_backend::db_backend()
            .remove_task(task_id)
            .map_err(|e| AIServiceError::DatabaseError(e.to_string()))?;
        Ok(true)
    }

    /// The turns of an OpenAI-style `(role, content)` message list, and the final user
    /// message among them (the prompt, for logging and the estimate).
    ///
    /// Leading system messages join into one system turn; user/assistant pairs become the
    /// examples; the last user message is the prompt. Tool and other roles are dropped:
    /// the caller folded them into text before.
    fn turns_for_messages(messages: Vec<(String, String)>) -> (Vec<ChatTurn>, String) {
        let mut system_prompt = String::new();
        let mut examples: Vec<crate::types::AIPromptExamples> = Vec::new();
        let mut current_user: Option<String> = None;

        for (role, content) in messages {
            match role.as_str() {
                "system" => {
                    if !system_prompt.is_empty() {
                        system_prompt.push('\n');
                    }
                    system_prompt.push_str(&content);
                }
                "user" => {
                    current_user = Some(match current_user.take() {
                        Some(previous) => format!("{previous}\n{content}"),
                        None => content,
                    });
                }
                "assistant" => {
                    if let Some(input) = current_user.take() {
                        examples.push(crate::types::AIPromptExamples {
                            input,
                            output: content,
                        });
                    }
                }
                _ => {}
            }
        }
        let prompt = current_user.unwrap_or_default();
        (turns_for(&system_prompt, &examples, prompt.clone()), prompt)
    }

    /// Run a chat-style prompt on `model_id` with a stateless message list and return the
    /// full response text and token counts. Backs the `/v1/chat/completions` paths the
    /// executor answers itself (Anthropic, the text tool fallback) and the harness.
    ///
    /// `json_schema` constrains the reply's text to JSON matching it, where the model's
    /// server can decode against a schema ([`ChatRequest::json_schema`]); the caller
    /// validates what comes back.
    pub async fn prompt_messages(
        &self,
        model_id: String,
        messages: Vec<(String, String)>,
        bill_to: Option<String>,
        json_schema: Option<serde_json::Value>,
    ) -> Result<PromptResult> {
        let resolved = Self::replace_model_variables(&model_id)?;
        let chat = self.chat_model(&resolved).await?;
        let (turns, final_prompt) = Self::turns_for_messages(messages);

        let prompt_tokens = estimate_token_count(&final_prompt);
        log::debug!(
            "🤖 prompt_messages input model={} text={:?}",
            resolved,
            truncate_for_log(&final_prompt)
        );
        let text = chat.chat(turns, Vec::new(), json_schema, None).await?.text;
        let completion_tokens = estimate_token_count(&text);
        log::debug!(
            "🤖 prompt_messages output model={} text={:?}",
            resolved,
            truncate_for_log(&text)
        );

        // Rate = 0 (unpriced model) makes this a no-op. Insufficient credits are checked
        // before the call (the /v1 handler answers 429); here they only log.
        Self::bill_prompt_if_authed(
            bill_to.as_deref(),
            &resolved,
            prompt_tokens,
            completion_tokens,
        );

        Ok(PromptResult {
            text,
            prompt_tokens,
            completion_tokens,
            model_id: resolved,
            stop_reason: None,
        })
    }

    /// Whether this model takes tools as definitions rather than as text rendered into the
    /// prompt: its endpoint's protocol can, and its `native_tools` flag says it should.
    /// False for a model that does not exist.
    pub fn model_supports_native_tools(model_id: &str) -> bool {
        let Ok(resolved) = Self::replace_model_variables(&model_id.to_string()) else {
            return false;
        };
        let db = crate::db_backend::db_backend();
        let Ok(Some(model)) = db.get_model(resolved) else {
            return false;
        };
        db.get_endpoint(&model.endpoint_id)
            .ok()
            .flatten()
            .is_some_and(|endpoint| model.uses_native_tools(&endpoint))
    }

    /// How many tokens an interpretation pass may generate, or `None` for no cap.
    ///
    /// Staging: a 34,700-token interpretation prompt on a 49,152 window let
    /// qwen think until `n_tokens = 49151` (`truncated = 1`) and return an
    /// empty answer. The first attempt leaves thinking on; this cap keeps that
    /// from overflowing the window, and `think: false` is the retry when the
    /// attempt comes back empty or cut off. The cap is the room the window
    /// leaves after this prompt, so it scales with the model instead of being
    /// a fixed constant: a floor keeps a prompt
    /// that nearly fills the window from getting nothing, and a ceiling stops
    /// a short prompt on a large window asking the server to generate a
    /// window's worth of JSON it will not use.
    ///
    /// `window` is the one the request runs at ([`Self::resolved_context_tokens`]:
    /// an Ollama client's resolved `num_ctx`, else the endpoint's `max_num_ctx`,
    /// which is unset by default), not the endpoint's ceiling alone.
    /// Without one nothing here knows the window, and a guess (the 16k context
    /// budget fallback) would cap a 35k-token prompt at the floor and
    /// truncate the JSON on every retry — so an unknown window sends no cap.
    /// `prompt_tokens` is the chars/4 estimate the billing path uses.
    ///
    /// The cap never exceeds the room: input plus output over the window is
    /// refused by servers that validate it, and sending the same request
    /// again cannot fix that. When the room is under the smallest useful
    /// answer, that is an error saying so, not a cap raised past the window.
    pub fn interpretation_max_output_tokens(
        window: Option<usize>,
        prompt_tokens: usize,
    ) -> Result<Option<u32>> {
        const MIN_OUTPUT: usize = 512;
        const MAX_OUTPUT: usize = 8_192;
        let Some(window) = window else {
            return Ok(None);
        };
        let room = window.saturating_sub(prompt_tokens);
        if room < MIN_OUTPUT {
            return Err(ContextBudgetExceeded {
                prompt_tokens,
                window,
                room,
                min_output: MIN_OUTPUT,
            }
            .into());
        }
        Ok(Some(room.min(MAX_OUTPUT) as u32))
    }

    /// The context window the model's endpoint is run at (`max_num_ctx` on
    /// the endpoint), in tokens, when the model and endpoint are known.
    fn model_context_tokens(model_id: &str) -> Option<usize> {
        let resolved = Self::replace_model_variables(&model_id.to_string()).ok()?;
        let db = crate::db_backend::db_backend();
        let model = db.get_model(resolved).ok()??;
        db.get_endpoint(&model.endpoint_id)
            .ok()??
            .max_num_ctx
            .map(|n| n as usize)
    }

    /// The context window the model's requests are actually run at, in
    /// tokens: the `num_ctx` its chat client resolves for it — an Ollama
    /// client's answer from `/api/show`, already capped at the endpoint's
    /// `max_num_ctx` — when it resolves one, else the endpoint's configured
    /// ceiling when it has one.
    ///
    /// A client can run the model far under the configured ceiling (the
    /// model's native window is smaller, or its metadata could not be read
    /// and it fell back to Ollama's 2,048), so the resolved answer is
    /// asked first: it is the value the request itself is sent with.
    async fn resolved_context_tokens(&self, model_id: &str) -> Option<usize> {
        let resolved = Self::replace_model_variables(&model_id.to_string()).ok()?;
        if let Ok(chat) = self.chat_model(&resolved).await {
            // The probe is part of this call's path: an Ollama client's
            // `num_ctx` resolution issues `/api/show`, which an endpoint
            // that cannot answer would stall for the client build's whole
            // 600 s — long past the request timeout the call itself runs
            // under. Bound it the same way.
            let timeout = endpoints::request_timeout(&chat.endpoint, CHAT_TIMEOUT);
            match tokio::time::timeout(
                timeout,
                chat.client.context_window_tokens(&chat.remote_model),
            )
            .await
            {
                Ok(Some(tokens)) => return Some(tokens as usize),
                Ok(None) => {}
                // The completion resolves `num_ctx` the same way once the
                // upstream recovers — and falls back to the same value when
                // it cannot. Budget for the request the model will be sent,
                // not a ceiling it will not see.
                Err(_) => {
                    if let Some(tokens) = chat.client.context_window_fallback_tokens() {
                        log::warn!(
                            "context window probe for {resolved} did not answer within {}s; \
                             budgeting for the client's num_ctx fallback",
                            timeout.as_secs()
                        );
                        return Some(tokens as usize);
                    }
                }
            }
        }
        Self::model_context_tokens(model_id)
    }

    /// The context window `model_id`'s requests run at, in tokens, when it is
    /// known: the same value [`Self::prompt_interpretation_pass`] checks a
    /// prompt against. Interpretation sizes its `existing` block from it.
    pub(crate) async fn context_window_tokens(&self, model_id: &str) -> Option<usize> {
        self.resolved_context_tokens(model_id).await
    }

    /// How many bytes of one outgoing request's message list the model's
    /// context window leaves room for: the window estimated at ~3 bytes of
    /// rendered chat JSON per token, halved — the other half is for the
    /// tool definitions, the rendered template and the model's own answer
    /// (a thinking model can spend a third of its window before any reply
    /// text exists).
    ///
    /// The cap protects the one guarantee every chat template relies on:
    /// the person's message reaches the model. A request whose rendered
    /// prompt overruns `num_ctx` does not fail at the client — the model
    /// server truncates oldest-first to fit, and the user turn is the
    /// oldest message in it. Ollama answers the result with
    /// `500 no user query found in messages`; an OpenAI-shaped server just
    /// answers a question it never saw. When the model's window is unknown
    /// the budget falls back to [`DEFAULT_CONTEXT_BUDGET_BYTES`].
    pub async fn context_budget_bytes(&self, model_id: &str) -> usize {
        match self.resolved_context_tokens(model_id).await {
            Some(tokens) => tokens * CONTEXT_BYTES_PER_TOKEN / 2,
            None => DEFAULT_CONTEXT_BUDGET_BYTES,
        }
    }

    /// The largest tool result a `run_with_tools` loop should feed back to
    /// this model, in bytes: a quarter of [`Self::context_budget_bytes`],
    /// clamped so a small window cannot starve a result to uselessness and
    /// a large one cannot unbound it — but never more than the budget
    /// minus [`TOOL_RESULT_OVERHEAD_BYTES`], so the result still fits in
    /// the request beside the question it answers. Without that second
    /// bound the 4 KiB floor exceeded a 2,048-token window's 3,072-byte
    /// budget: a result between the two went in whole and the trim, with
    /// nothing else left to drop, could only replace it by the elision
    /// stub — where a truncated copy would have fit.
    ///
    /// The full result still lands on the session's transcript row — this
    /// bounds only what the model sees.
    pub async fn tool_result_max_bytes(&self, model_id: &str) -> usize {
        let budget = self.context_budget_bytes(model_id).await;
        clamp_tool_result_bytes(budget / 4).min(budget.saturating_sub(TOOL_RESULT_OVERHEAD_BYTES))
    }

    /// Prompt a model with a complete turn list and tool definitions, getting
    /// back whatever text it wrote and any calls it wants dispatched.
    ///
    /// The counterpart of [`Self::prompt_messages`] for models that take tools as
    /// definitions. Gate it on [`Self::model_supports_native_tools`]: a client that does
    /// not carry tools refuses rather than silently drops them.
    pub async fn prompt_with_tools(
        &self,
        model_id: String,
        turns: Vec<ChatTurn>,
        tools: Vec<ToolSpec>,
        bill_to: Option<String>,
    ) -> Result<ChatReply> {
        let resolved = Self::replace_model_variables(&model_id)?;
        let chat = self.chat_model(&resolved).await?;

        // Estimated before the turns are handed over, because everything below
        // goes on the wire and the caller is charged for all of it. Billing
        // runs on this number: `ChatReply.usage` reports the provider's exact
        // counts but does not replace the estimate.
        let prompt_tokens: usize = turns
            .iter()
            .map(estimate_turn_tokens)
            .chain(tools.iter().map(|tool| {
                estimate_token_count(&tool.name)
                    + estimate_token_count(&tool.description)
                    + estimate_token_count(&tool.parameters.to_string())
            }))
            .sum();

        let reply = chat.chat(turns, tools, None, None).await?;
        let completion_tokens = estimate_reply_tokens(&reply);

        log::debug!(
            "🤖 prompt_with_tools model={} text={:?} calls={}",
            resolved,
            truncate_for_log(&reply.text),
            reply.tool_calls.len()
        );

        Self::bill_prompt_if_authed(
            bill_to.as_deref(),
            &resolved,
            prompt_tokens,
            completion_tokens,
        );

        Ok(reply)
    }

    /// Streaming variant of [`Self::prompt_messages`]. Returns the token stream, and a
    /// oneshot for the final [`PromptResult`] (the full text and token counts, for the
    /// closing SSE event). Billed when the stream completes, on success only.
    pub async fn prompt_messages_stream(
        &self,
        model_id: String,
        messages: Vec<(String, String)>,
        bill_to: Option<String>,
    ) -> Result<(
        mpsc::UnboundedReceiver<String>,
        oneshot::Receiver<Result<PromptResult>>,
    )> {
        let resolved = Self::replace_model_variables(&model_id)?;
        let chat = self.chat_model(&resolved).await?;
        let (turns, final_prompt) = Self::turns_for_messages(messages);

        let (token_tx, token_rx) = mpsc::unbounded_channel::<String>();
        let (done_tx, done_rx) = oneshot::channel::<Result<PromptResult>>();
        tokio::spawn(async move {
            // Whether this really streams is the provider's business: one that can pushes
            // text as the model writes it, one that cannot answers in a single chunk.
            let result = chat
                .chat_stream(turns, token_tx)
                .await
                .map(|reply| PromptResult {
                    prompt_tokens: estimate_token_count(&final_prompt),
                    completion_tokens: estimate_token_count(&reply.text),
                    text: reply.text,
                    model_id: resolved.clone(),
                    stop_reason: reply.stop_reason,
                });
            Self::bill_and_forward_stream_result(bill_to, &resolved, result, done_tx).await;
        });

        Ok((token_rx, done_rx))
    }

    pub async fn prompt(
        &self,
        task_id: String,
        prompt: String,
        bill_to: Option<String>,
    ) -> Result<PromptResult> {
        self.prompt_with(task_id, prompt, bill_to, None).await
    }

    /// An interpretation pass. The first attempt leaves reasoning on and caps
    /// output at the room the window leaves ([`Self::interpretation_max_output_tokens`]),
    /// so thinking cannot overflow the window. A size problem — an empty answer,
    /// a reply cut at the cap (`done_reason` / `finish_reason` `"length"`), or
    /// the server reporting the context was exceeded — retries that same pass
    /// once with reasoning off. Anything else is returned as-is.
    pub async fn prompt_interpretation(
        &self,
        task_id: String,
        prompt: String,
    ) -> Result<PromptResult> {
        self.prompt_interpretation_pass(task_id, prompt, None).await
    }

    /// [`Self::prompt_interpretation`] with a flag the parse loop shares.
    /// Once a pass falls back to no reasoning, later calls that see the flag
    /// stay there instead of spending another reasoning attempt.
    ///
    /// The empty-content retry (a parsed answer with nothing in it, on a pass
    /// that had transcript items) and the zero-base retry are the caller's.
    /// Both use [`Self::prompt_interpretation_call`] with the size retry off,
    /// so neither nests another thinking-off attempt.
    pub(crate) async fn prompt_interpretation_pass(
        &self,
        task_id: String,
        prompt: String,
        stick_no_thinking: Option<&std::sync::atomic::AtomicBool>,
    ) -> Result<PromptResult> {
        self.prompt_interpretation_call(task_id, prompt, stick_no_thinking, true)
            .await
    }

    /// [`Self::prompt_interpretation_pass`] with the size retry optional.
    ///
    /// `allow_size_retry` is false when the caller is already an extra ask
    /// (the empty-answer retry, or the zero-base retry after thinking was
    /// turned off). That call must not nest another thinking-off attempt.
    pub(crate) async fn prompt_interpretation_call(
        &self,
        task_id: String,
        prompt: String,
        stick_no_thinking: Option<&std::sync::atomic::AtomicBool>,
        allow_size_retry: bool,
    ) -> Result<PromptResult> {
        let task = crate::db_backend::db_backend()
            .get_task(task_id.clone())
            .map_err(|e| anyhow::anyhow!("Database error: {}", e))?
            .ok_or_else(|| anyhow::anyhow!("Task not found for task_id: {}", task_id))?;
        let model_id = Self::replace_model_variables(&task.model_id)?;
        // The input is the whole conversation `prompt_with` sends: the task's
        // system prompt and examples count against the window as much as the prompt.
        // The chars/4 estimate runs low against a real tokenizer; charge the
        // margin before comparing it to the window.
        let input_tokens = interpretation_budget_tokens(estimate_turns_tokens(&turns_for_task(
            &task,
            prompt.clone(),
        )));
        let window = self.resolved_context_tokens(&model_id).await;
        let cap = Self::interpretation_max_output_tokens(window, input_tokens)?;

        let already_off =
            stick_no_thinking.is_some_and(|flag| flag.load(std::sync::atomic::Ordering::Relaxed));
        if already_off {
            let result = self
                .prompt_with(task_id.clone(), prompt, None, Some((true, cap)))
                .await;
            if let Ok(reply) = &result {
                log_suspect_reply(&task_id, 2, reply);
            }
            return result;
        }

        if !allow_size_retry {
            let result = self
                .prompt_with(task_id.clone(), prompt, None, Some((false, cap)))
                .await;
            if let Ok(reply) = &result {
                log_suspect_reply(&task_id, 1, reply);
            }
            return result;
        }

        let first = self
            .prompt_with(task_id.clone(), prompt.clone(), None, Some((false, cap)))
            .await;
        if let Ok(reply) = &first {
            log_suspect_reply(&task_id, 1, reply);
        }
        let size_problem = match &first {
            Ok(result) => interpretation_reply_needs_no_thinking(result),
            Err(error) => context_was_exceeded(error),
        };
        if !size_problem {
            return first;
        }
        if let Some(flag) = stick_no_thinking {
            flag.store(true, std::sync::atomic::Ordering::Relaxed);
        }
        log::warn!(
            "interpretation: reasoning reply was empty, cut at the cap, or exceeded \
             the context; retrying once with thinking off"
        );
        let second = self
            .prompt_with(task_id.clone(), prompt, None, Some((true, cap)))
            .await;
        if let Ok(reply) = &second {
            log_suspect_reply(&task_id, 2, reply);
        }
        second
    }

    /// [`Self::prompt`] with a generation constraint. `disable_thinking` asks
    /// the endpoint to leave the thinking channel off, where it accepts that;
    /// the cap bounds generated tokens. `None` is today's prompt. Interpretation
    /// sends the cap with thinking on first, and this constraint with thinking
    /// off only when that attempt hits a size problem.
    pub async fn prompt_with(
        &self,
        task_id: String,
        prompt: String,
        bill_to: Option<String>,
        generation: Option<(bool, Option<u32>)>,
    ) -> Result<PromptResult> {
        let task = crate::db_backend::db_backend()
            .get_task(task_id.clone())
            .map_err(|e| anyhow::anyhow!("Database error: {}", e))?
            .ok_or_else(|| anyhow::anyhow!("Task not found for task_id: {}", task_id))?;

        let model_id = Self::replace_model_variables(&task.model_id)?;

        let prompt_tokens = estimate_token_count(&prompt);
        let prompt_chars = prompt.chars().count();
        log::info!(
            "🤖 prompt start model={} chars={} tokens_in={}",
            model_id,
            prompt_chars,
            prompt_tokens
        );
        // LOGGING.md policy: "prompt/response bodies (truncated)" belong at
        // debug. The start/done info lines above only carry char/token
        // counts — this is the only place the actual text is ever logged
        // (LlmRequestSent/LlmResponseReceived cover the interpretation
        // engine's own event bus, but that's gated on emit_ctx and never
        // reaches the `log` crate, so it doesn't show up under RUST_LOG=debug).
        log::debug!(
            "🤖 prompt input model={} text={:?}",
            model_id,
            truncate_for_log(&prompt)
        );
        let started = std::time::Instant::now();

        // Symmetry rule (see rust-executor/LOGGING.md): every `start` info
        // line gets exactly one companion — either `done` on success or a
        // `failed` line on error.
        let reply_result: Result<ChatReply> = async {
            let chat = self.chat_model(&model_id).await?;
            chat.chat(turns_for_task(&task, prompt), Vec::new(), None, generation)
                .await
        }
        .await;

        let reply = match reply_result {
            Ok(reply) => reply,
            Err(e) => {
                log::error!(
                    "❌ 🤖 prompt failed model={} latency={}ms tokens_in={} err={}",
                    model_id,
                    started.elapsed().as_millis(),
                    prompt_tokens,
                    e
                );
                return Err(e);
            }
        };
        let text = reply.text;
        let completion_tokens = estimate_token_count(&text);
        log::info!(
            "✅ 🤖 prompt done model={} latency={}ms tokens_in={} tokens_out={}",
            model_id,
            started.elapsed().as_millis(),
            prompt_tokens,
            completion_tokens
        );
        log::debug!(
            "🤖 prompt output model={} text={:?}",
            model_id,
            truncate_for_log(&text)
        );

        // Bill via the shared host_rates helper. See prompt_messages.
        Self::bill_prompt_if_authed(
            bill_to.as_deref(),
            &model_id,
            prompt_tokens,
            completion_tokens,
        );

        Ok(PromptResult {
            text,
            prompt_tokens,
            completion_tokens,
            model_id,
            stop_reason: reply.stop_reason,
        })
    }

    /// Bill a completed stream result (on success only, matching
    /// [`Self::prompt_messages`]) and relay it to the caller's oneshot.
    ///
    /// Runs inside the forwarder spawned by
    /// [`Self::prompt_messages_stream`]; exposed as an associated function
    /// so the streaming billing behaviour is unit-testable without a live
    /// LLM channel.
    pub(crate) async fn bill_and_forward_stream_result(
        bill_to: Option<String>,
        model_id: &str,
        result: Result<PromptResult>,
        done_tx: oneshot::Sender<Result<PromptResult>>,
    ) {
        if let Ok(pr) = &result {
            Self::bill_prompt_if_authed(
                bill_to.as_deref(),
                model_id,
                pr.prompt_tokens,
                pr.completion_tokens,
            );
        }
        let _ = done_tx.send(result);
    }

    /// Shared post-compute billing hook for prompt paths.
    ///
    /// unit = (prompt_tokens + completion_tokens), matching the token-
    /// length estimate that estimate_token_count() computes (chars/4).
    /// This mirrors what the transcription worker does with word_count,
    /// so every AI billing path routes through the same shape.
    ///
    /// `bill_to` is the managed agent the request acts as, by DID; the main agent pays
    /// nothing.
    fn bill_prompt_if_authed(
        bill_to: Option<&str>,
        model_id: &str,
        prompt_tokens: usize,
        completion_tokens: usize,
    ) {
        let Some(agent_did) = bill_to else {
            return;
        };
        let total_tokens = prompt_tokens.saturating_add(completion_tokens);
        // Ignore result: rate=0 no-ops, InsufficientCredits is logged
        // inside bill_ai_operation. Prompt has already run so we don't
        // want to fail the caller on a bookkeeping-only issue.
        let _ = crate::billing::bill_ai_operation(
            agent_did,
            model_id,
            "ai_prompt",
            total_tokens,
            "tokens",
        );
    }

    /// Shared post-compute billing hook for embed paths.
    fn bill_embed_if_authed(bill_to: Option<&str>, model_id: &str, token_count: usize) {
        let Some(agent_did) = bill_to else {
            return;
        };
        let _ = crate::billing::bill_ai_operation(
            agent_did,
            model_id,
            "ai_embedding",
            token_count,
            "tokens",
        );
    }

    // -------------------------------------
    // Embedding
    // -------------------------------------

    /// Embed one text. See [`Self::embed_batch`].
    pub async fn embed(
        &self,
        model: String,
        text: String,
        caller: Option<&RequestContext>,
    ) -> Result<EmbedResult> {
        let batch = self.embed_batch(&model, vec![text], caller).await?;
        Ok(EmbedResult {
            embeddings: batch.vectors.into_iter().next().unwrap_or_default(),
            token_count: batch.token_count,
        })
    }

    /// The id of the embedding model `requested` names: a model's id, else the name of an
    /// embedding model; [`DEFAULT_MODEL`]: see [`Self::default_model`].
    fn embedding_model_id(requested: &str, caller: Option<&RequestContext>) -> Result<String> {
        if requested == DEFAULT_MODEL {
            return Self::default_model(ModelType::Embedding, caller);
        }
        let models = crate::db_backend::db_backend().get_models()?;
        models
            .iter()
            .find(|m| m.id == requested)
            .or_else(|| {
                models
                    .iter()
                    .find(|m| m.name == requested && m.model_type == ModelType::Embedding)
            })
            .map(|model| model.id.clone())
            .ok_or_else(|| {
                crate::db::InvalidModel(format!(
                    "No EMBEDDING model has the id or name '{requested}' on this executor \
                     ('{DEFAULT_MODEL}' names its default)"
                ))
                .into()
            })
    }

    /// The model a caller gets by naming [`DEFAULT_MODEL`]: the default of `model_type`, else
    /// the first model of that type. An executor with no model of the type answers an error
    /// that says how to get one; nothing is downloaded or installed on a request (local AI
    /// installs only through `ai.localInstall`, `ad4m-executor local-ai install` or the
    /// Docker image's `INCLUDE_MODELS`). The operator (`caller`) is told to set up local AI
    /// or register a model; any other caller, to ask the operator.
    fn default_model(model_type: ModelType, caller: Option<&RequestContext>) -> Result<String> {
        if let Some(id) = Self::default_or_first(&model_type)? {
            return Ok(id);
        }
        let what = if caller.is_some_and(RequestContext::is_operator) {
            "set up local AI (launcher Settings → AI, or ai.localInstall) or register a model on an endpoint"
        } else {
            "ask the operator to set up local AI"
        };
        Err(local::LocalAiRefused(format!(
            "No default {model_type} model on this executor: {what}"
        ))
        .into())
    }

    /// The default model of `model_type`, else the first registered one.
    fn default_or_first(model_type: &ModelType) -> Result<Option<String>> {
        let models = crate::db_backend::db_backend().get_models()?;
        let default = crate::db_backend::db_backend()
            .get_default_model(model_type.clone())?
            .filter(|id| {
                models
                    .iter()
                    .any(|m| m.id == *id && m.model_type == *model_type)
            });
        Ok(default.or_else(|| {
            models
                .iter()
                .find(|m| m.model_type == *model_type)
                .map(|m| m.id.clone())
        }))
    }

    /// Embed `texts` with the embedding model `model` (an id or a name), in one request to
    /// its endpoint, and bill `caller`'s user for the input tokens. `None`: an internal
    /// caller, billed nothing.
    pub async fn embed_batch(
        &self,
        model: &str,
        texts: Vec<String>,
        caller: Option<&RequestContext>,
    ) -> Result<EmbedBatch> {
        let model_id = Self::embedding_model_id(model, caller)?;
        let estimate: usize = texts.iter().map(|t| estimate_token_count(t)).sum();
        log::debug!(
            "🤖 embed start model={} n={} tokens_in={}",
            model_id,
            texts.len(),
            estimate
        );
        let started = std::time::Instant::now();
        self.load_if_missing(&model_id, &self.embedders).await;
        let embedder = self
            .embedders
            .lock()
            .await
            .get(&model_id)
            .cloned()
            .ok_or_else(|| anyhow!("The embedding model '{model}' is not loaded"))?;
        let count = texts.len();
        let timeout =
            endpoints::request_timeout(&embedder.endpoint, providers::embed::EMBED_TIMEOUT);
        let call = async {
            let _slot = endpoints::request_slot(&embedder.endpoint).await;
            embedder.client.embed(&embedder.remote_model, &texts).await
        };
        let reply = match tokio::time::timeout(timeout, call).await {
            Ok(reply) => reply,
            Err(_) => Err(providers::http::UpstreamUnreachable {
                url: embedder.endpoint.base_url.to_string(),
                timed_out: true,
                detail: format!("no answer within {}s", timeout.as_secs()),
            }
            .into()),
        }
        .inspect_err(|e| {
            endpoints::after_failed_request(&embedder.endpoint.id, &embedder.remote_model, e)
        })?;
        let token_count = reply.prompt_tokens.map_or(estimate, |n| n as usize);
        let vectors = reply.vectors;
        log::debug!(
            "✅ 🤖 embed done model={} n={} latency={}ms tokens_in={}",
            model_id,
            count,
            started.elapsed().as_millis(),
            token_count
        );

        Self::bill_embed_if_authed(
            caller.and_then(RequestContext::user_did),
            &model_id,
            token_count,
        );

        Ok(EmbedBatch {
            vectors,
            token_count,
        })
    }

    // -------------------------------------
    // Transcription
    // -------------------------------------

    /// Open a stream on the transcription model `model_id`: each utterance fed goes to its
    /// endpoint as one request.
    pub async fn open_transcription_stream(
        &self,
        model_id: String,
        caller: &RequestContext,
    ) -> Result<String> {
        let model_id = if model_id == DEFAULT_MODEL {
            Self::default_model(ModelType::Transcription, Some(caller))?
        } else {
            model_id
        };
        let (client, remote_model, endpoint_id) = transcription::endpoint_transcriber(&model_id)?;
        let (agent_did, user_did) = transcription_stream_owner(caller.acts_as())?;
        Ok(self
            .open_remote_stream(
                model_id,
                remote_model,
                endpoint_id,
                Arc::new(client),
                agent_did,
                user_did,
            )
            .await)
    }

    /// Open a stream whose utterances `client` transcribes with the upstream model
    /// `remote_model` on endpoint `endpoint_id`, billed as `model_id` to `agent_did`, its text
    /// sent to `user_did`.
    async fn open_remote_stream(
        &self,
        model_id: String,
        remote_model: String,
        endpoint_id: String,
        client: Arc<dyn providers::audio::RemoteTranscribe>,
        agent_did: Option<String>,
        user_did: String,
    ) -> String {
        self.open_remote_stream_in(
            model_id,
            remote_model,
            endpoint_id,
            client,
            agent_did,
            user_did,
            None,
        )
        .await
    }

    /// As [`Self::open_remote_stream`], and the worker sends each completion record here.
    #[cfg(test)]
    #[allow(clippy::too_many_arguments)]
    async fn open_remote_stream_observed(
        &self,
        model_id: String,
        remote_model: String,
        endpoint_id: String,
        client: Arc<dyn providers::audio::RemoteTranscribe>,
        agent_did: Option<String>,
        user_did: String,
        completions: mpsc::UnboundedSender<transcription::UtteranceCompletion>,
    ) -> String {
        self.open_remote_stream_in(
            model_id,
            remote_model,
            endpoint_id,
            client,
            agent_did,
            user_did,
            Some(completions),
        )
        .await
    }

    /// Eight utterances may wait. One more is in the worker. `try_send` refuses the next.
    #[allow(clippy::too_many_arguments)]
    async fn open_remote_stream_in(
        &self,
        model_id: String,
        remote_model: String,
        endpoint_id: String,
        client: Arc<dyn providers::audio::RemoteTranscribe>,
        agent_did: Option<String>,
        user_did: String,
        completions: Option<mpsc::UnboundedSender<transcription::UtteranceCompletion>>,
    ) -> String {
        let stream_id = uuid::Uuid::new_v4().to_string();
        let (utterances, queue) = mpsc::channel(transcription::MAX_WAITING_UTTERANCES);
        let (text_broadcast_tx, _) = tokio::sync::broadcast::channel::<String>(64);
        log::info!("Opening transcription stream {stream_id} on model {model_id} ({remote_model})");
        let worker = transcription::RemoteStream {
            stream_id: stream_id.clone(),
            model_id: model_id.clone(),
            remote_model,
            endpoint_id,
            client,
            agent_did: agent_did.clone(),
            user_did,
            listeners: text_broadcast_tx.clone(),
            gate: Some(transcription::SpeechGate::new()),
            completions,
        };
        let task = tokio::spawn(worker.run(queue));
        #[cfg(not(test))]
        drop(task);

        self.transcription_streams.lock().await.insert(
            stream_id.clone(),
            TranscriptionSession {
                utterances,
                model_id,
                last_activity: Arc::new(Mutex::new(tokio::time::Instant::now())),
                in_flight: Default::default(),
                text_broadcast_tx,
                agent_did,
                #[cfg(test)]
                worker: Some(task),
            },
        );
        stream_id
    }

    /// Feed one utterance (16 kHz mono) to a stream.
    ///
    /// Answers once the utterance is transcribed and its text published, after every
    /// utterance fed before it; an upstream failure is the error. The pieces a streaming
    /// upstream sent before it failed stay published, and nothing more is.
    pub async fn feed_transcription_stream(
        &self,
        stream_id: &String,
        audio_samples: Vec<f32>,
        caller: &RequestContext,
    ) -> Result<()> {
        self.queue_utterance(stream_id, audio_samples, caller)
            .await?
            .await
    }

    /// Queue one utterance (16 kHz mono) on a stream, and answer what its feed answers
    /// ([`Self::feed_transcription_stream`]) without waiting for it: utterances keep the
    /// order they were queued in.
    pub async fn queue_utterance(
        &self,
        stream_id: &String,
        audio_samples: Vec<f32>,
        caller: &RequestContext,
    ) -> Result<FeedAnswer> {
        self.admit_utterance(stream_id, audio_samples, caller)
            .await
            .map_err(|rejected| rejected.error)
    }

    /// Queue one utterance, or give the samples back with the reason they were not queued.
    ///
    /// Ownership is checked before the queue is touched, so a caller who does not own the
    /// stream learns nothing about how full it is. The map lock is not held across a wait
    /// for capacity. Only an accepted utterance updates activity and the in-flight count.
    /// Dropping the returned future releases that count and does not free a queue slot:
    /// the slot is the channel, and it stays taken until the worker takes the audio.
    pub(crate) async fn admit_utterance(
        &self,
        stream_id: &String,
        audio_samples: Vec<f32>,
        caller: &RequestContext,
    ) -> std::result::Result<FeedAnswer, RejectedUtterance> {
        let map_lock = self.transcription_streams.lock().await;
        let Some(stream) = map_lock.get(stream_id) else {
            return Err(RejectedUtterance {
                samples: audio_samples,
                error: anyhow!(AIServiceError::StreamNotFound),
            });
        };
        if let Err(error) = Self::verify_stream_ownership(stream, caller) {
            return Err(RejectedUtterance {
                samples: audio_samples,
                error,
            });
        }
        let sample_count = audio_samples.len();
        if sample_count > transcription::MAX_UTTERANCE_SAMPLES {
            return Err(RejectedUtterance {
                samples: audio_samples,
                error: anyhow!(AIServiceError::UtteranceTooLarge {
                    samples: sample_count,
                    limit: transcription::MAX_UTTERANCE_SAMPLES,
                }),
            });
        }
        let (done, outcome) = oneshot::channel();
        let utterance = transcription::Utterance {
            samples: audio_samples,
            done,
            enqueued_at: tokio::time::Instant::now(),
        };
        // Refused here, while the map is still locked, and nothing is queued.
        match stream.utterances.try_send(utterance) {
            Ok(()) => {}
            Err(mpsc::error::TrySendError::Full(utterance)) => {
                return Err(RejectedUtterance {
                    samples: utterance.samples,
                    error: anyhow!(AIServiceError::UtteranceQueueFull),
                });
            }
            Err(mpsc::error::TrySendError::Closed(utterance)) => {
                return Err(RejectedUtterance {
                    samples: utterance.samples,
                    error: anyhow!(AIServiceError::TranscriptionStreamClosed),
                });
            }
        }
        *stream.last_activity.lock().await = tokio::time::Instant::now();
        // Counted while the map is still locked, so the reaper never sees the utterance
        // queued and not counted. The answer holds it: answered or dropped, it ends.
        let in_flight = InFlight::count(stream);
        let stream_id = stream_id.clone();
        Ok(Box::pin(async move {
            let _in_flight = in_flight;
            outcome
                .await
                .map_err(|_| anyhow!("Transcription stream {stream_id} ended before it answered"))?
        }))
    }

    /// Stop the worker. Utterances already accepted then fail, as they do when it panics.
    #[cfg(test)]
    async fn abort_transcription_worker(&self, stream_id: &str) {
        let map = self.transcription_streams.lock().await;
        if let Some(session) = map.get(stream_id) {
            if let Some(worker) = &session.worker {
                worker.abort();
            }
        }
    }

    /// The text of a stream, as it is published (`/v1/realtime`).
    pub async fn subscribe_transcription_text(
        &self,
        stream_id: &String,
        caller: &RequestContext,
    ) -> Result<tokio::sync::broadcast::Receiver<String>> {
        let map_lock = self.transcription_streams.lock().await;
        let stream = map_lock
            .get(stream_id)
            .ok_or(AIServiceError::StreamNotFound)?;
        Self::verify_stream_ownership(stream, caller)?;
        Ok(stream.text_broadcast_tx.subscribe())
    }

    /// Close a stream. Utterances already fed to a stream on an endpoint are still answered.
    pub async fn close_transcription_stream(
        &self,
        stream_id: &String,
        caller: &RequestContext,
    ) -> Result<()> {
        let mut map_lock = self.transcription_streams.lock().await;
        let stream = map_lock
            .get(stream_id)
            .ok_or(AIServiceError::StreamNotFound)?;
        Self::verify_stream_ownership(stream, caller)?;
        map_lock.remove(stream_id);
        Ok(())
    }

    /// Verify that the caller (the agent its request acts as) owns the given transcription
    /// session. In single-user mode, ownership is not enforced. In multi-user mode the rule
    /// of every owned resource (`api::guards::owns`): the operator reaches every stream; any
    /// other authenticated session only the streams of the agent it acts as (a grant on the
    /// main agent only the main agent's, owner `None`; a user only their own); an anonymous
    /// caller none.
    fn verify_stream_ownership(
        session: &TranscriptionSession,
        caller: &RequestContext,
    ) -> Result<()> {
        let multi_user_enabled = crate::db_backend::db_backend()
            .get_multi_user_enabled()
            .map_err(|e| anyhow!("Failed to read the multi-user setting: {}", e))?;

        if !multi_user_enabled {
            // Single-user mode — no ownership enforcement
            return Ok(());
        }

        let agent = caller.acts_as();
        let owned = caller.session.is_authenticated()
            && session.agent_did.as_deref() == agent.managed_did();
        if caller.is_operator() || owned {
            Ok(())
        } else {
            Err(anyhow!(
                "Authorization error: caller does not own this transcription stream"
            ))
        }
    }

    /// Rewrite model `model_id` and build its client again. A refused rewrite (an endpoint
    /// that does not exist) changes nothing; a client that does not build is the error,
    /// with the row already rewritten.
    pub async fn update_model(&self, model_id: String, model_config: ModelInput) -> Result<()> {
        log::info!("Updating model: {} with: {:?}", model_id, model_config);
        crate::db_backend::db_backend()
            .get_model(model_id.clone())?
            .ok_or_else(|| anyhow!("Model not found: {}", model_id))?;
        Self::check_endpoint_serves(&model_config)?;
        // `context`, not a new error, so the API can still tell an `InvalidModel`.
        crate::db_backend::db_backend()
            .update_model(&model_id, &model_config)
            .context("Failed to update model in database")?;
        self.reload_model(model_id).await
    }

    /// Close the streams on `model_id`: each one keeps the URL and key of the endpoint it
    /// opened with. The utterances they already took are answered.
    async fn close_streams_of(&self, model_id: &str) {
        self.transcription_streams
            .lock()
            .await
            .retain(|_, stream| stream.model_id != model_id);
    }

    /// Builds a model's client again from its stored row, after the row changed: an update
    /// of the model, or of the endpoint it runs on.
    pub(crate) async fn reload_model(&self, model_id: String) -> Result<()> {
        let model = crate::db_backend::db_backend()
            .get_model(model_id.clone())?
            .ok_or_else(|| anyhow!("Model not found after update: {}", model_id))?;
        // A stream on the model keeps the client it opened with: closed, so no more audio
        // goes to the endpoint as it was.
        self.close_streams_of(&model_id).await;
        self.init_model(&model).await
    }

    pub async fn remove_model(&self, model_id: String) -> Result<()> {
        crate::db_backend::db_backend()
            .get_model(model_id.clone())?
            .ok_or_else(|| anyhow!("Model not found: {}", model_id))?;
        self.drop_clients(&model_id).await;
        self.close_streams_of(&model_id).await;
        crate::db_backend::db_backend()
            .remove_model(&model_id)
            .map_err(|e| anyhow!("Failed to remove model from database: {}", e))
    }
}

#[cfg(test)]
mod tests {
    use super::providers::{ChatTurn, ToolCall};
    use crate::db::Ad4mDb;

    fn call(arguments: serde_json::Value) -> ToolCall {
        ToolCall {
            id: "toolu_01Eg163G7WZHsU3H4jik7nNC".to_string(),
            name: "update_schema".to_string(),
            arguments,
        }
    }

    #[test]
    fn a_turn_with_no_tool_metadata_is_estimated_from_its_text() {
        let turn = ChatTurn::user("hello there");
        assert_eq!(
            estimate_turn_tokens(&turn),
            estimate_token_count("hello there")
        );
    }

    #[test]
    fn a_calls_arguments_are_billed_not_just_its_text() {
        // The arguments are the payload in an agentic loop — a schema patch, a
        // query, a document — and they dwarf whatever the model said alongside.
        let patch = serde_json::json!({
            "patches": [{ "targetId": "root", "node": { "type": "Column", "props": {
                "gap": "400", "p": "500", "bg": "surface", "r": "400"
            }}}]
        });

        let plain = ChatTurn::assistant("Applying that now.");
        let calling = ChatTurn::assistant_calling("Applying that now.", vec![call(patch)]);

        assert!(
            estimate_turn_tokens(&calling) > estimate_turn_tokens(&plain) + 20,
            "the call should add far more than its name, got {} vs {}",
            estimate_turn_tokens(&calling),
            estimate_turn_tokens(&plain)
        );
    }

    #[test]
    fn a_tool_result_is_billed_for_the_id_it_answers() {
        let bare = ChatTurn::user("42");
        let answering = ChatTurn::tool_result("toolu_01Eg163G7WZHsU3H4jik7nNC", "42");

        assert!(estimate_turn_tokens(&answering) > estimate_turn_tokens(&bare));
    }

    #[test]
    fn several_calls_in_one_turn_each_count() {
        let one = ChatTurn::assistant_calling("", vec![call(serde_json::json!({ "a": 1 }))]);
        let two = ChatTurn::assistant_calling(
            "",
            vec![
                call(serde_json::json!({ "a": 1 })),
                call(serde_json::json!({ "a": 1 })),
            ],
        );

        assert_eq!(estimate_turn_tokens(&two), estimate_turn_tokens(&one) * 2);
    }

    #[test]
    fn a_replied_call_bills_its_name_and_arguments_but_not_its_id() {
        let reply = |calls| super::ChatReply {
            text: String::new(),
            tool_calls: calls,
            usage: Default::default(),
            stop_reason: None,
        };
        let arguments = serde_json::json!({ "a": 1 });
        let expected = super::estimate_token_count("update_schema")
            + super::estimate_token_count(&arguments.to_string());

        assert_eq!(
            super::estimate_reply_tokens(&reply(vec![call(arguments)])),
            expected
        );
    }

    use super::*;
    use crate::types::{AIPromptExamplesInput, EndpointKind};
    use std::sync::atomic::{AtomicUsize, Ordering};

    /// A fresh service on a fresh in-memory database.
    fn service() -> AIService {
        Ad4mDb::init_global_instance(":memory:").expect("Ad4mDb to initialize");
        AIService::empty()
    }

    /// A saved endpoint of `kind` at `url`, without a key.
    fn saved_endpoint(kind: EndpointKind, url: &str) -> Endpoint {
        let endpoint = Endpoint::for_test("upstream", kind, url, "");
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        endpoint
    }

    fn model_on(endpoint: &Endpoint, model_type: ModelType, remote: &str) -> ModelInput {
        ModelInput {
            name: format!("{model_type}-model"),
            model_type,
            endpoint_id: endpoint.id.clone(),
            remote_model: remote.into(),
            native_tools: None,
        }
    }

    #[tokio::test]
    async fn a_fresh_executor_loads_no_model() {
        let service = service();
        service.load().await.unwrap();
        assert!(service.llms.lock().await.is_empty());
        assert!(service.embedders.lock().await.is_empty());
        let error = match service
            .embed("not-registered".into(), "text".into(), None)
            .await
        {
            Ok(_) => panic!("no embedding model is configured"),
            Err(error) => error,
        };
        assert!(error.to_string().contains("No EMBEDDING model"), "{error}");
    }

    /// A new service loads the database's models in the background and says when it is
    /// done: local AI's autostart waits for that, so the load cannot overwrite the clients
    /// the runtimes' registration builds.
    #[tokio::test]
    async fn a_new_service_says_when_its_models_are_loaded() {
        Ad4mDb::init_global_instance(":memory:").expect("Ad4mDb to initialize");
        let endpoint = saved_endpoint(EndpointKind::LlamaServer, "http://127.0.0.1:9");
        let id = Ad4mDb::with_global_instance(|db| {
            db.add_model(&model_on(&endpoint, ModelType::Llm, "m"))
        })
        .unwrap();
        let service = AIService::new().unwrap();
        tokio::time::timeout(Duration::from_secs(10), service.wait_loaded())
            .await
            .expect("the load ends");
        assert!(service.llms.lock().await.contains_key(&id));
    }

    fn embeddings_answer(n: usize) -> String {
        serde_json::json!({
            "data": (0..n).map(|i| serde_json::json!({ "index": i, "embedding": [1.0, 2.0] })).collect::<Vec<_>>(),
        })
        .to_string()
    }

    // A request never installs local AI: the operator's embed on the default, on an executor
    // with no embedding model, is an error that says how to get one, and it reaches no
    // endpoint. Local AI installs only through its explicit paths (`ai.localInstall`).
    #[tokio::test]
    async fn without_an_embedding_model_the_default_is_an_error_that_says_how_to_get_one() {
        let mut upstream = mockito::Server::new_async().await;
        let embeds = upstream
            .mock("POST", "/v1/embeddings")
            .expect(0)
            .create_async()
            .await;
        let service = service();
        saved_endpoint(EndpointKind::LlamaServer, &upstream.url());

        let operator = RequestContext::operator_for_test();
        let error = match service
            .embed(DEFAULT_MODEL.into(), "one".into(), Some(&operator))
            .await
        {
            Ok(_) => panic!("no embedding model is registered"),
            Err(error) => error,
        };
        assert!(
            error.downcast_ref::<local::LocalAiRefused>().is_some(),
            "{error}"
        );
        assert_eq!(
            error.to_string(),
            "No default EMBEDDING model on this executor: set up local AI (launcher Settings → \
             AI, or ai.localInstall) or register a model on an endpoint"
        );
        assert!(service.embedders.lock().await.is_empty(), "nothing set up");
        embeds.assert_async().await;
    }

    // A caller that names a model that is not there (`bert`, dev's default) gets an error
    // that names the default, and nothing is set up for it: no alias.
    #[tokio::test]
    async fn a_missing_named_model_is_an_error_and_sets_nothing_up() {
        let service = service();
        saved_endpoint(EndpointKind::LlamaServer, "http://127.0.0.1:9");
        let error = match service.embed("bert".into(), "text".into(), None).await {
            Ok(_) => panic!("bert is not a model here"),
            Err(error) => error,
        };
        assert!(
            error.to_string().contains("'default' names its default"),
            "{error}"
        );
        assert!(service.embedders.lock().await.is_empty(), "nothing set up");
    }

    // With embedding models registered, the default is the default model, else the first.
    #[tokio::test]
    async fn the_default_is_the_types_default_model_else_its_first() {
        let mut first_server = mockito::Server::new_async().await;
        let mut second_server = mockito::Server::new_async().await;
        let first_hits = first_server
            .mock("POST", "/v1/embeddings")
            .with_body(embeddings_answer(1))
            .expect(1)
            .create_async()
            .await;
        let second_hits = second_server
            .mock("POST", "/v1/embeddings")
            .with_body(embeddings_answer(1))
            .expect(1)
            .create_async()
            .await;
        let service = service();
        let first = saved_endpoint(EndpointKind::LlamaServer, &first_server.url());
        let second = Endpoint::for_test(
            "second",
            EndpointKind::LlamaServer,
            &second_server.url(),
            "",
        );
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&second)).unwrap();
        service
            .add_model(model_on(&first, ModelType::Embedding, "a"))
            .await
            .unwrap();
        let mut on_second = model_on(&second, ModelType::Embedding, "b");
        on_second.name = "second-model".into();
        let second_id = service.add_model(on_second).await.unwrap();

        // No default: the first.
        service
            .embed(DEFAULT_MODEL.into(), "x".into(), None)
            .await
            .unwrap();
        first_hits.assert_async().await;
        // The default.
        service
            .set_default_model(ModelType::Embedding, second_id)
            .await
            .unwrap();
        service
            .embed(DEFAULT_MODEL.into(), "x".into(), None)
            .await
            .unwrap();
        second_hits.assert_async().await;
    }

    // ── the context budget ────────────────────────────────────────────────
    //
    // The budget one request's message list is trimmed to follows the
    // context window the request itself is sent at — for an Ollama model
    // the `num_ctx` its client resolves from `/api/show`, already capped at
    // the endpoint's `max_num_ctx` — not the endpoint's configured ceiling
    // alone. A model whose native window sits under the ceiling, or whose
    // metadata cannot be read at all, runs at less than it.

    /// A model on an Ollama endpoint whose `/api/show` answers `show_body`
    /// (or not at all): the service and the model's id.
    async fn ollama_model_at(upstream: &mockito::ServerGuard) -> (AIService, String) {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Ollama, &upstream.url());
        let model = service
            .add_model(model_on(&endpoint, ModelType::Llm, "m"))
            .await
            .unwrap();
        (service, model)
    }

    #[tokio::test]
    async fn an_ollama_budget_is_sized_from_the_window_the_model_runs_at() {
        // A native 4,096-token window under a configured 8,192 ceiling: the
        // budget is sized from 4,096 — the `num_ctx` the request goes out
        // with — not from the ceiling it merely respects.
        let mut upstream = mockito::Server::new_async().await;
        let show = upstream
            .mock("POST", "/api/show")
            .with_body(r#"{"model_info":{"qwen3.context_length":4096}}"#)
            .create_async()
            .await;
        let service = service();
        let mut endpoint =
            Endpoint::for_test("upstream", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model = service
            .add_model(model_on(&endpoint, ModelType::Llm, "m"))
            .await
            .unwrap();

        assert_eq!(
            service.context_budget_bytes(&model).await,
            4_096 * CONTEXT_BYTES_PER_TOKEN / 2
        );
        show.assert_async().await;
    }

    #[tokio::test]
    async fn an_ollama_budget_without_a_configured_cap_uses_the_native_window() {
        // No `max_num_ctx` at all used to mean the unknown-window default
        // (64 KiB), whatever the model actually runs at. The client's
        // resolved window — 8,192 here — is the real answer.
        let mut upstream = mockito::Server::new_async().await;
        upstream
            .mock("POST", "/api/show")
            .with_body(r#"{"model_info":{"qwen3.context_length":8192}}"#)
            .create_async()
            .await;
        let (service, model) = ollama_model_at(&upstream).await;

        assert_eq!(
            service.context_budget_bytes(&model).await,
            8_192 * CONTEXT_BYTES_PER_TOKEN / 2
        );
    }

    #[tokio::test]
    async fn an_ollama_budget_falls_back_to_the_clients_own_num_ctx_fallback() {
        // `/api/show` refuses: the client sends its own 2,048 `num_ctx`
        // fallback, so the budget follows it rather than the 64 KiB default
        // or the endpoint's ceiling.
        let mut upstream = mockito::Server::new_async().await;
        upstream
            .mock("POST", "/api/show")
            .with_status(404)
            .create_async()
            .await;
        let (service, model) = ollama_model_at(&upstream).await;

        assert_eq!(
            service.context_budget_bytes(&model).await,
            2_048 * CONTEXT_BYTES_PER_TOKEN / 2
        );
    }

    #[tokio::test]
    async fn a_hung_window_probe_budgets_the_clients_fallback_inside_the_request_timeout() {
        // `/api/show` holds the connection open forever: the probe is part
        // of this call's path, so it is bounded by the endpoint's request
        // timeout, not the provider client's 600 s. Its failure answers
        // what the completion itself resolves on the same failure — the
        // client's own 2,048 `num_ctx` fallback.
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = listener.local_addr().unwrap();
        let _held = tokio::spawn(async move {
            let (_socket, _) = listener.accept().await.unwrap();
            std::future::pending::<()>().await;
        });
        let service = service();
        let mut endpoint = Endpoint::for_test(
            "upstream",
            EndpointKind::Ollama,
            &format!("http://{address}"),
            "",
        );
        endpoint.request_timeout_secs = Some(1);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model = service
            .add_model(model_on(&endpoint, ModelType::Llm, "m"))
            .await
            .unwrap();

        let budget = tokio::time::timeout(
            Duration::from_secs(10),
            service.context_budget_bytes(&model),
        )
        .await
        .expect("the probe is bounded by the endpoint's request timeout");
        assert_eq!(budget, 2_048 * CONTEXT_BYTES_PER_TOKEN / 2);
    }

    #[tokio::test]
    async fn a_non_ollama_model_keeps_the_ceiling_and_the_unknown_fallback() {
        // An endpoint that resolves no window of its own keeps the old
        // answers: the configured `max_num_ctx` when it has one, the 64 KiB
        // default when the model is unknown entirely.
        let service = service();
        let mut capped = Endpoint::for_test(
            "capped",
            EndpointKind::LlamaServer,
            "http://127.0.0.1:9",
            "",
        );
        capped.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&capped)).unwrap();
        let model = service
            .add_model(model_on(&capped, ModelType::Llm, "m"))
            .await
            .unwrap();
        assert_eq!(
            service.context_budget_bytes(&model).await,
            8_192 * CONTEXT_BYTES_PER_TOKEN / 2
        );
        assert_eq!(
            service
                .context_budget_bytes("a-model-nobody-registered")
                .await,
            DEFAULT_CONTEXT_BUDGET_BYTES
        );
    }

    #[tokio::test]
    async fn a_result_cap_never_outgrows_the_budget_it_feeds() {
        // A 2,048-token window budgets 3,072 bytes of request — under the
        // clamp's 4 KiB floor, which let a 3,200-byte result through whole:
        // bigger than the request it joins, the trim could only elide it.
        // The cap stays under the budget minus the message's overhead, so
        // the result is truncated and keeps most of its data instead.
        let service = service();
        let mut small =
            Endpoint::for_test("small", EndpointKind::LlamaServer, "http://127.0.0.1:9", "");
        small.max_num_ctx = Some(2_048);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&small)).unwrap();
        let model = service
            .add_model(model_on(&small, ModelType::Llm, "m"))
            .await
            .unwrap();

        let budget = service.context_budget_bytes(&model).await;
        assert_eq!(budget, 2_048 * CONTEXT_BYTES_PER_TOKEN / 2);
        let cap = service.tool_result_max_bytes(&model).await;
        assert!(
            cap <= budget - TOOL_RESULT_OVERHEAD_BYTES,
            "the cap {cap} must leave room in the {budget}B request"
        );

        let result = "x".repeat(3_200);
        let fed = harness::cap_tool_result(&result, cap);
        assert!(
            fed.contains("[truncated:"),
            "truncated, not passed whole nor elided: {fed:?}"
        );
        assert!(
            fed.chars().filter(|c| *c == 'x').count() > 1_000,
            "most of the result's data kept: {fed:?}"
        );
    }

    // A stream on the default, on an executor with no transcription model, opens nothing:
    // the operator is told to set up local AI or register a model, and nothing installs.
    #[tokio::test]
    async fn without_a_transcription_model_the_default_stream_is_an_error_that_says_how() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let service = service();
        let error = match service
            .open_transcription_stream(DEFAULT_MODEL.into(), &RequestContext::operator_for_test())
            .await
        {
            Ok(_) => panic!("no transcription model is registered"),
            Err(error) => error,
        };
        assert!(
            error.downcast_ref::<local::LocalAiRefused>().is_some(),
            "{error}"
        );
        assert!(
            error.to_string().contains(
                "set up local AI (launcher Settings → AI, or ai.localInstall) or register a model"
            ),
            "{error}"
        );
        assert!(service.transcription_streams.lock().await.is_empty());
    }

    // Only the operator can set up local AI (`ai.localInstall`): an app or a user that names
    // the default on an executor without the model is told to ask the operator.
    #[tokio::test]
    async fn a_caller_other_than_the_operator_is_told_to_ask_the_operator() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let service = service();
        let transcribe = vec![crate::agent::capabilities::AI_TRANSCRIBE_CAPABILITY.clone()];
        for caller in [
            RequestContext::app_for_test(transcribe.clone()),
            RequestContext::user_for_test("did:key:z6MkUser", transcribe.clone()),
        ] {
            let error = match service
                .open_transcription_stream(DEFAULT_MODEL.into(), &caller)
                .await
            {
                Ok(_) => panic!("no transcription model is registered"),
                Err(error) => error,
            };
            assert!(
                error
                    .to_string()
                    .contains("ask the operator to set up local AI"),
                "{error}"
            );
        }
        // `ai.embed` and `/v1/embeddings` as an app, and the executor's own embeds (`None`).
        let prompt = RequestContext::app_for_test(vec![
            crate::agent::capabilities::AI_PROMPT_CAPABILITY.clone(),
        ]);
        for caller in [Some(&prompt), None] {
            let error = match service
                .embed(DEFAULT_MODEL.into(), "text".into(), caller)
                .await
            {
                Ok(_) => panic!("no embedding model is registered"),
                Err(error) => error,
            };
            assert_eq!(
                error.to_string(),
                "No default EMBEDDING model on this executor: ask the operator to set up \
                 local AI"
            );
        }
    }

    // The default endpoint has no `max_num_ctx`. A 16k guess for its window would cap a
    // 35k-token interpretation prompt at the floor and truncate the JSON on every retry.
    #[tokio::test]
    async fn an_interpretation_cap_needs_a_known_window_and_none_is_sent_without_one() {
        let service = service();
        let unset = saved_endpoint(EndpointKind::LlamaServer, "http://127.0.0.1:9");
        let unset_model = service
            .add_model(model_on(&unset, ModelType::Llm, "m"))
            .await
            .unwrap();
        assert_eq!(
            AIService::interpretation_max_output_tokens(
                service.resolved_context_tokens(&unset_model).await,
                35_000
            )
            .unwrap(),
            None,
            "an unknown window sends no cap"
        );

        let mut sized =
            Endpoint::for_test("sized", EndpointKind::LlamaServer, "http://127.0.0.1:8", "");
        sized.max_num_ctx = Some(49_152);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&sized)).unwrap();
        let sized_model = service
            .add_model(model_on(&sized, ModelType::Llm, "m"))
            .await
            .unwrap();
        // Room after a 35k prompt is 14,152: the ceiling applies.
        assert_eq!(
            AIService::interpretation_max_output_tokens(
                service.resolved_context_tokens(&sized_model).await,
                35_000
            )
            .unwrap(),
            Some(8_192)
        );
        // The cap is the room itself down to the smallest useful answer...
        assert_eq!(
            AIService::interpretation_max_output_tokens(
                service.resolved_context_tokens(&sized_model).await,
                48_640
            )
            .unwrap(),
            Some(512)
        );
        // ...and below that it is an error, never a cap past the window.
        let error = AIService::interpretation_max_output_tokens(
            service.resolved_context_tokens(&sized_model).await,
            48_900,
        )
        .expect_err("252 tokens of room cannot hold an answer");
        assert!(error.to_string().contains("context budget"), "{error}");
    }

    // The cap is the room after everything the request carries: a 3,000-token system prompt
    // and a 1,000-token prompt on an 8,192 window leave under 4,192, not the 7,192 the
    // prompt alone would leave.
    #[tokio::test]
    async fn an_interpretation_cap_counts_the_system_prompt_and_examples() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let completion = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(|request| {
                let body: serde_json::Value =
                    serde_json::from_slice(request.body().unwrap()).unwrap();
                let cap = body["max_tokens"].as_u64().unwrap_or(u64::MAX);
                cap <= 8_192 - 4_000
            })
            .with_body(r#"{"choices":[{"message":{"content":"{}"}}]}"#)
            .expect(1)
            .create_async()
            .await;
        let mut endpoint =
            Endpoint::for_test("sized", EndpointKind::LlamaServer, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model_id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "m"))
            .await
            .unwrap();
        let task = service
            .add_task(
                AITaskInput {
                    name: "interpret".into(),
                    model_id,
                    system_prompt: "s".repeat(12_000),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap();
        service
            .prompt_interpretation(task.task_id, "p".repeat(4_000))
            .await
            .unwrap();
        completion.assert_async().await;
    }

    // The cap is budgeted against the window the request runs at: a model whose own window
    // is 4,096 under a 131,072 ceiling leaves 1,096 tokens after a 3,000-token prompt, not
    // the 8,192 the ceiling would.
    #[tokio::test]
    async fn an_interpretation_cap_is_sized_from_the_resolved_window_not_the_ceiling() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(r#"{"model_info":{"qwen3.context_length":4096}}"#)
            .create_async()
            .await;
        let chat = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body: serde_json::Value =
                    serde_json::from_slice(request.body().unwrap()).unwrap();
                let cap = body["options"]["num_predict"].as_u64().unwrap_or(u64::MAX);
                cap <= 1_096
            })
            .with_body(r#"{"message":{"role":"assistant","content":"{}"},"done":true}"#)
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ceiling", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(131_072);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model_id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "m"))
            .await
            .unwrap();
        let task = service
            .add_task(
                AITaskInput {
                    name: "interpret".into(),
                    model_id,
                    system_prompt: "s".into(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap();
        service
            .prompt_interpretation(task.task_id, "p".repeat(12_000))
            .await
            .unwrap();
        chat.assert_async().await;
    }

    // From a stored task to the wire: an interpretation task on an OpenAI reasoning model
    // sends `max_completion_tokens` (o-series reject `max_tokens`) and no thinking switch.
    // A complete answer is not retried with thinking off.
    #[tokio::test]
    async fn an_interpretation_on_an_openai_o_series_model_sends_no_max_tokens() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let completion = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(|request| {
                let body: serde_json::Value =
                    serde_json::from_slice(request.body().unwrap()).unwrap();
                body.get("max_tokens").is_none()
                    && body["max_completion_tokens"].as_u64().is_some()
                    && body.get("chat_template_kwargs").is_none()
            })
            .with_body(r#"{"choices":[{"message":{"content":"{}"},"finish_reason":"stop"}]}"#)
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("o", EndpointKind::OpenAi, &upstream.url(), "k");
        endpoint.max_num_ctx = Some(200_000);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let model_id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "o3-mini"))
            .await
            .unwrap();
        let task = service
            .add_task(
                AITaskInput {
                    name: "interpret".into(),
                    model_id,
                    system_prompt: "s".into(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap();
        service
            .prompt_interpretation(task.task_id, "p".into())
            .await
            .unwrap();
        completion.assert_async().await;
    }

    #[test]
    fn a_context_exceeded_error_is_a_size_problem_and_a_transport_error_is_not() {
        let exceeded = anyhow::anyhow!("the request exceeds the available context size");
        let length = anyhow::anyhow!("context_length_exceeded");
        let budget = anyhow::anyhow!(
            "context budget: the prompt is about 100 tokens and the model's window is 128"
        );
        let transport =
            anyhow::anyhow!("Could not reach http://127.0.0.1:11434: connection refused");
        assert!(super::context_was_exceeded(&exceeded));
        assert!(super::context_was_exceeded(&length));
        assert!(!super::context_was_exceeded(&budget));
        assert!(!super::context_was_exceeded(&transport));
    }

    /// A sentence that looks like the budget error is not one. Only the error
    /// the budget check returns splits a batch. A server overflow still does.
    #[test]
    fn overflow_review_budget_lookalike_is_not_an_overflow() {
        let real = AIService::interpretation_max_output_tokens(Some(100), 90)
            .expect_err("a prompt with no room is a budget error");
        assert!(
            prompt_does_not_fit(&real),
            "the budget check's own error must split, got {real:#}"
        );
        let wrapped = real.context("AIService::prompt failed");
        assert!(
            prompt_does_not_fit(&wrapped),
            "wrapping the budget error must not hide it, got {wrapped:#}"
        );

        let lookalike = anyhow::anyhow!(
            "context budget: the prompt is about 10 tokens and the model's window is 20, leaving 0"
        );
        assert!(
            !prompt_does_not_fit(&lookalike),
            "a matching sentence is not the budget error and must not retire a source"
        );

        let throttled = anyhow::anyhow!(crate::ai_service::providers::http::UpstreamStatus {
            url: "https://context.example/api/chat".into(),
            status: reqwest::StatusCode::TOO_MANY_REQUESTS,
            body: "rate limit exceeded".into(),
            retry_after: None,
        });
        assert!(
            !prompt_does_not_fit(&throttled.context("AIService::prompt failed")),
            "a rate limit must not retire a source, whatever its URL says"
        );
        let deadline = anyhow::anyhow!(crate::ai_service::providers::http::UpstreamStatus {
            url: "http://127.0.0.1:11434/api/chat".into(),
            status: reqwest::StatusCode::GATEWAY_TIMEOUT,
            body: "context deadline exceeded".into(),
            retry_after: None,
        });
        assert!(
            !prompt_does_not_fit(&deadline.context("AIService::prompt failed")),
            "a timeout must leave its source retryable"
        );
        assert!(
            !prompt_does_not_fit(&anyhow::anyhow!("context deadline exceeded")),
            "a Go timeout message without a server status is not an overflow either"
        );
        let url_only = anyhow::anyhow!(crate::ai_service::providers::http::UpstreamStatus {
            url: "https://context.example/api/chat".into(),
            status: reqwest::StatusCode::BAD_REQUEST,
            body: "quota exceeded".into(),
            retry_after: None,
        });
        assert!(
            !prompt_does_not_fit(&url_only),
            "only the body names an overflow, not the URL"
        );
        let refused = anyhow::anyhow!(crate::ai_service::providers::http::UpstreamStatus {
            url: "http://127.0.0.1:8080/v1/chat/completions".into(),
            status: reqwest::StatusCode::BAD_REQUEST,
            body: "the request exceeds the available context size".into(),
            retry_after: None,
        });
        assert!(
            prompt_does_not_fit(&refused.context("AIService::prompt failed")),
            "a server that refuses the prompt as too long must still split"
        );

        let server = anyhow::anyhow!("context length exceeded");
        assert!(
            prompt_does_not_fit(&server.context("AIService::prompt failed")),
            "a server context overflow must still split"
        );
    }

    fn request_json(request: &mockito::Request) -> serde_json::Value {
        serde_json::from_slice(request.body().unwrap()).unwrap()
    }

    async fn interpretation_task_on(service: &AIService, endpoint: &Endpoint) -> String {
        let model_id = service
            .add_model(model_on(endpoint, ModelType::Llm, "qwen3"))
            .await
            .unwrap();
        service
            .add_task(
                AITaskInput {
                    name: "interpret".into(),
                    model_id,
                    system_prompt: "s".into(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap()
            .task_id
    }

    // First attempt leaves thinking on and still sends the cap. A complete
    // answer is not sent again with thinking off.
    #[tokio::test]
    async fn an_interpretation_starts_with_thinking_on_and_a_complete_reply_is_not_retried() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(
                r#"{"capabilities":["completion","thinking"],"model_info":{"qwen3.context_length":8192}}"#,
            )
            .expect_at_least(1)
            .create_async()
            .await;
        let first = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body.get("think").is_none() && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":"{}"},"done":true,"done_reason":"stop"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ollama", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;

        let result = service
            .prompt_interpretation(task_id, "p".into())
            .await
            .unwrap();
        assert_eq!(result.text, "{}");
        first.assert_async().await;
    }

    // An empty or length-cut first reply is one size failure: exactly one
    // retry, and that retry is the no-thinking request.
    #[tokio::test]
    async fn an_empty_or_length_cut_interpretation_retries_once_with_thinking_off() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(
                r#"{"capabilities":["completion","thinking"],"model_info":{"qwen3.context_length":8192}}"#,
            )
            .expect_at_least(1)
            .create_async()
            .await;
        // Created first, matched second: mockito tries the newest mock first.
        let retry = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body["think"] == false && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":"{\"ok\":true}"},"done":true,"done_reason":"stop"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let first = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body.get("think").is_none() && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":""},"done":true,"done_reason":"length"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ollama", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;

        let result = service
            .prompt_interpretation(task_id, "p".into())
            .await
            .unwrap();
        assert_eq!(result.text, "{\"ok\":true}");
        first.assert_async().await;
        retry.assert_async().await;
    }

    /// The warn line for an empty reply and for a one-token reply names the
    /// task, the attempt (1 = thinking on, 2 = thinking off) and the token
    /// count, and debug-quotes the raw text. A reply longer than 200 chars is
    /// cut on a char boundary, including when a multibyte char sits on it.
    ///
    /// There is no log-capture seam (`log::set_logger` may already be taken),
    /// so this checks the line the warn emits. The test below checks the
    /// retry still makes exactly two model calls.
    #[test]
    fn an_interpretation_suspect_reply_log_quotes_empty_one_token_and_caps_at_200_chars() {
        let empty = suspect_reply_log_line("86802", 1, "", 0);
        let one = suspect_reply_log_line("86802", 2, "\n", 1);
        let zee = suspect_reply_log_line("86802", 2, "Z", 1);
        assert!(empty.contains("task_id=86802"), "{empty}");
        assert!(empty.contains("attempt=1"), "{empty}");
        assert!(empty.contains("tokens_out=0"), "{empty}");
        assert!(
            empty.contains(&format!("{:?}", "")),
            "an empty reply must be visible, got {empty}"
        );
        assert!(one.contains("attempt=2"), "{one}");
        assert!(one.contains("tokens_out=1"), "{one}");
        assert!(
            one.contains(&format!("{:?}", "\n")),
            "a lone newline must be visible, got {one}"
        );
        assert!(
            zee.contains(&format!("{:?}", "Z")),
            "the one-token text must be in the line, got {zee}"
        );

        // 199 ASCII chars, then a 3-byte char as the 200th (byte 200 is inside
        // it), then another multibyte char that must not appear.
        let mut long = "a".repeat(199);
        long.push('你');
        long.push('界');
        long.push_str(&"b".repeat(80));
        assert!(!long.is_char_boundary(200), "the cap must not split 你");
        let kept: String = long.chars().take(200).collect();
        let too_far: String = long.chars().take(201).collect();
        assert_eq!(kept.chars().count(), 200);
        let line = suspect_reply_log_line("86802", 1, &long, 80);
        assert!(line.contains("attempt=1"), "{line}");
        assert!(line.contains("tokens_out=80"), "{line}");
        assert!(
            line.contains(&format!("{:?}", kept)),
            "the first 200 chars, multibyte included, must be logged, got {line}"
        );
        assert!(
            !line.contains(&format!("{:?}", too_far)),
            "char 201 must be cut, got {line}"
        );
        assert!(!line.contains('界'), "{line}");
        assert!(!line.contains('b'), "{line}");
    }

    // Empty on the thinking-on attempt, one token on the thinking-off retry:
    // still exactly two model calls. No third attempt.
    #[tokio::test]
    async fn an_empty_then_one_token_interpretation_makes_exactly_two_calls() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(
                r#"{"capabilities":["completion","thinking"],"model_info":{"qwen3.context_length":8192}}"#,
            )
            .expect_at_least(1)
            .create_async()
            .await;
        let retry = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body["think"] == false && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":"Z"},"done":true,"done_reason":"stop"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let first = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body.get("think").is_none() && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":""},"done":true,"done_reason":"stop"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ollama", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;

        let result = service
            .prompt_interpretation_call(task_id, "p".into(), None, true)
            .await
            .unwrap();
        assert_eq!(result.text, "Z");
        assert_eq!(result.completion_tokens, 1);
        first.assert_async().await;
        retry.assert_async().await;
    }

    // llama-server: a reply cut at the cap (`finish_reason: length`) is the
    // same size failure, even when some answer text came back.
    #[tokio::test]
    async fn a_length_cut_llama_server_interpretation_retries_once_with_thinking_off() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let retry = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(|request| {
                let body = request_json(request);
                body["chat_template_kwargs"]["enable_thinking"] == false
                    && body["max_tokens"].as_u64().is_some()
            })
            .with_body(r#"{"choices":[{"message":{"content":"{}"},"finish_reason":"stop"}]}"#)
            .expect(1)
            .create_async()
            .await;
        let first = upstream
            .mock("POST", "/v1/chat/completions")
            .match_request(|request| {
                let body = request_json(request);
                body.get("chat_template_kwargs").is_none() && body["max_tokens"].as_u64().is_some()
            })
            .with_body(
                r#"{"choices":[{"message":{"content":"{\"inst"},"finish_reason":"length"}]}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let mut endpoint =
            Endpoint::for_test("llama", EndpointKind::LlamaServer, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;

        let result = service
            .prompt_interpretation(task_id, "p".into())
            .await
            .unwrap();
        assert_eq!(result.text, "{}");
        first.assert_async().await;
        retry.assert_async().await;
    }

    // The server saying the context was exceeded is the same size failure.
    #[tokio::test]
    async fn a_context_exceeded_interpretation_retries_once_with_thinking_off() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(
                r#"{"capabilities":["completion","thinking"],"model_info":{"qwen3.context_length":8192}}"#,
            )
            .expect_at_least(1)
            .create_async()
            .await;
        let retry = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body["think"] == false && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_body(
                r#"{"message":{"role":"assistant","content":"{}"},"done":true,"done_reason":"stop"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let first = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| {
                let body = request_json(request);
                body.get("think").is_none() && body["options"]["num_predict"].as_u64().is_some()
            })
            .with_status(400)
            .with_body(r#"{"error":"the request exceeds the available context size"}"#)
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ollama", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;

        let result = service
            .prompt_interpretation(task_id, "p".into())
            .await
            .unwrap();
        assert_eq!(result.text, "{}");
        first.assert_async().await;
        retry.assert_async().await;
    }

    // Once a pass fell back, a later call on the same flag does not try reasoning again.
    #[tokio::test]
    async fn a_fallen_back_interpretation_pass_stays_without_thinking() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let _show = upstream
            .mock("POST", "/api/show")
            .with_body(
                r#"{"capabilities":["completion","thinking"],"model_info":{"qwen3.context_length":8192}}"#,
            )
            .expect_at_least(1)
            .create_async()
            .await;
        let no_thinking = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| request_json(request)["think"] == false)
            .with_body(
                r#"{"message":{"role":"assistant","content":"{}"},"done":true,"done_reason":"stop"}"#,
            )
            .expect(2)
            .create_async()
            .await;
        let reasoning = upstream
            .mock("POST", "/api/chat")
            .match_request(|request| request_json(request).get("think").is_none())
            .with_body(
                r#"{"message":{"role":"assistant","content":""},"done":true,"done_reason":"length"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let mut endpoint = Endpoint::for_test("ollama", EndpointKind::Ollama, &upstream.url(), "");
        endpoint.max_num_ctx = Some(8_192);
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        let task_id = interpretation_task_on(&service, &endpoint).await;
        let stick = std::sync::atomic::AtomicBool::new(false);

        service
            .prompt_interpretation_pass(task_id.clone(), "p".into(), Some(&stick))
            .await
            .unwrap();
        assert!(stick.load(std::sync::atomic::Ordering::Relaxed));
        // The next parse retry must not spend another reasoning attempt.
        service
            .prompt_interpretation_pass(task_id, "p".into(), Some(&stick))
            .await
            .unwrap();
        reasoning.assert_async().await;
        no_thinking.assert_async().await;
    }

    #[tokio::test]
    async fn a_task_prompts_its_model_on_its_endpoint() {
        let service = service();
        let mut upstream = mockito::Server::new_async().await;
        let completion = upstream
            .mock("POST", "/v1/chat/completions")
            .match_body(mockito::Matcher::PartialJson(serde_json::json!({
                "model": "qwen3:8b",
                "messages": [
                    { "role": "system", "content": "Answer in French." },
                    { "role": "user", "content": "hi" },
                    { "role": "assistant", "content": "salut" },
                    { "role": "user", "content": "thanks" }
                ]
            })))
            .with_body(r#"{"choices":[{"message":{"content":"merci"}}]}"#)
            .create_async()
            .await;
        let endpoint = saved_endpoint(EndpointKind::LlamaServer, &upstream.url());
        let model_id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "qwen3:8b"))
            .await
            .unwrap();
        let task = service
            .add_task(
                AITaskInput {
                    name: "french".into(),
                    model_id,
                    system_prompt: "Answer in French.".into(),
                    prompt_examples: vec![AIPromptExamplesInput {
                        input: "hi".into(),
                        output: "salut".into(),
                    }],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap();

        let answer = service
            .prompt(task.task_id, "thanks".into(), None)
            .await
            .unwrap();
        assert_eq!(answer.text, "merci");
        completion.assert_async().await;
    }

    #[tokio::test]
    async fn a_task_on_a_model_that_is_not_loaded_is_refused() {
        let service = service();
        let refused = service
            .add_task(
                AITaskInput {
                    name: "t".into(),
                    model_id: "no-such-model".into(),
                    system_prompt: String::new(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await;
        assert!(refused.is_err());
        assert!(AIService::get_tasks().unwrap().is_empty());
    }

    #[tokio::test]
    async fn an_embedding_model_on_an_endpoint_without_embeddings_is_not_kept() {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Anthropic, "https://api.anthropic.com");
        assert!(service
            .add_model(model_on(&endpoint, ModelType::Embedding, "claude"))
            .await
            .is_err());
        assert!(Ad4mDb::with_global_instance(|db| db.get_models())
            .unwrap()
            .is_empty());
    }

    /// The capabilities `endpoint` has in the database now.
    fn stored_capabilities(endpoint: &Endpoint) -> Vec<crate::types::AiCapability> {
        Ad4mDb::with_global_instance(|db| db.get_endpoint(&endpoint.id))
            .unwrap()
            .unwrap()
            .capabilities
    }

    #[tokio::test]
    async fn an_audio_model_on_an_endpoint_without_an_audio_route_is_refused_and_leaves_it_as_it_was(
    ) {
        // Ollama has no /v1/audio routes: a transcription model on it used to be saved as
        // READY, gave the endpoint the transcription capability, and failed only when a
        // stream was opened.
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Ollama, "http://127.0.0.1:11434");
        let before = stored_capabilities(&endpoint);
        for model_type in [ModelType::Transcription, ModelType::Speech] {
            let error = service
                .add_model(model_on(&endpoint, model_type, "qwen3:8b"))
                .await
                .expect_err("Ollama serves no audio");
            assert!(
                error.downcast_ref::<crate::db::InvalidModel>().is_some(),
                "a bad request, not an internal error: {error}"
            );
            assert!(error.to_string().contains("/v1/audio/"), "{error}");
        }
        assert!(Ad4mDb::with_global_instance(|db| db.get_models())
            .unwrap()
            .is_empty());
        assert_eq!(stored_capabilities(&endpoint), before);
    }

    #[tokio::test]
    async fn a_refused_embedding_model_does_not_give_its_endpoint_the_capability() {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Anthropic, "https://api.anthropic.com");
        let before = stored_capabilities(&endpoint);
        assert!(service
            .add_model(model_on(&endpoint, ModelType::Embedding, "claude"))
            .await
            .is_err());
        assert_eq!(stored_capabilities(&endpoint), before);
    }

    #[tokio::test]
    async fn an_audio_server_takes_transcription_and_speech_models() {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::OpenAiAudio, "http://127.0.0.1:8000");
        for model_type in [ModelType::Transcription, ModelType::Speech] {
            service
                .add_model(model_on(
                    &endpoint,
                    model_type,
                    "Systran/faster-whisper-small",
                ))
                .await
                .unwrap();
        }
        assert_eq!(
            Ad4mDb::with_global_instance(|db| db.get_models())
                .unwrap()
                .len(),
            2
        );
    }

    #[tokio::test]
    async fn an_update_to_a_type_the_endpoint_cannot_serve_is_refused_and_keeps_the_model() {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Ollama, "http://127.0.0.1:11434");
        let id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "qwen3:8b"))
            .await
            .unwrap();
        let error = service
            .update_model(
                id.clone(),
                model_on(&endpoint, ModelType::Transcription, "qwen3:8b"),
            )
            .await
            .expect_err("Ollama serves no transcription");
        assert!(error.downcast_ref::<crate::db::InvalidModel>().is_some());
        let model = Ad4mDb::with_global_instance(|db| db.get_model(id.clone()))
            .unwrap()
            .unwrap();
        assert_eq!(model.model_type, ModelType::Llm);
        assert!(service.llms.lock().await.contains_key(&id));
    }

    #[tokio::test]
    async fn a_model_updated_to_another_type_moves_to_that_types_clients() {
        let service = service();
        let endpoint = saved_endpoint(EndpointKind::Ollama, "http://127.0.0.1:11434");
        let id = service
            .add_model(model_on(&endpoint, ModelType::Llm, "qwen3:8b"))
            .await
            .unwrap();
        assert!(service.llms.lock().await.contains_key(&id));

        service
            .update_model(
                id.clone(),
                model_on(&endpoint, ModelType::Embedding, "nomic-embed-text"),
            )
            .await
            .unwrap();
        assert!(!service.llms.lock().await.contains_key(&id));
        let embedder = service.embedders.lock().await.get(&id).cloned().unwrap();
        assert_eq!(embedder.remote_model, "nomic-embed-text");

        service.remove_model(id.clone()).await.unwrap();
        assert!(!service.embedders.lock().await.contains_key(&id));
    }

    #[test]
    fn a_saved_endpoint_with_a_key_over_plain_http_builds_no_client() {
        // The load path: an endpoint saved before the handlers refused this reaches client
        // construction without passing through them.
        let endpoint = Endpoint::for_test(
            "lan",
            EndpointKind::Anthropic,
            "http://192.168.1.10:8080",
            "sk-ant",
        );
        let error = match providers::chat_client(&endpoint) {
            Ok(_) => panic!("a key over plain http to a remote host is refused"),
            Err(error) => error,
        };
        assert!(error.to_string().contains("plain HTTP"), "{error}");
        assert!(
            error.to_string().contains("192.168.1.10"),
            "names the URL: {error}"
        );
    }

    /// A client that counts the calls it is answering at once, and the most it saw.
    #[derive(Default)]
    struct Counting {
        now: AtomicUsize,
        most: AtomicUsize,
    }

    #[async_trait::async_trait]
    impl RemoteChat for Counting {
        async fn chat(&self, _request: ChatRequest) -> Result<ChatReply> {
            let now = self.now.fetch_add(1, Ordering::SeqCst) + 1;
            self.most.fetch_max(now, Ordering::SeqCst);
            sleep(Duration::from_millis(20)).await;
            self.now.fetch_sub(1, Ordering::SeqCst);
            Ok(ChatReply {
                text: "ok".into(),
                ..Default::default()
            })
        }
    }

    // There is no per-model thread to serialise prompts any more: the endpoint's cap is what
    // limits them, on the task and harness paths as on /v1.
    #[tokio::test]
    async fn an_endpoints_concurrency_cap_holds_for_prompts_and_none_is_no_limit() {
        for (cap, expected) in [(Some(1), 1), (None, 4)] {
            let mut endpoint =
                Endpoint::for_test("capped", EndpointKind::Vllm, "http://127.0.0.1:9", "");
            endpoint.max_concurrent = cap;
            let client = Arc::new(Counting::default());
            let chat = ChatModel {
                client: client.clone(),
                remote_model: "m".into(),
                endpoint: Arc::new(endpoint),
            };
            let calls = (0..4).map(|_| chat.chat(vec![ChatTurn::user("hi")], vec![], None, None));
            for reply in futures::future::join_all(calls).await {
                assert_eq!(reply.unwrap().text, "ok");
            }
            assert_eq!(client.most.load(Ordering::SeqCst), expected, "cap {cap:?}");
        }
    }

    /// A loopback URL nothing listens on: a request to it is refused.
    pub(super) fn dead_url() -> String {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        drop(listener);
        format!("http://127.0.0.1:{port}")
    }

    /// An OpenAI endpoint at a dead URL whose last check found it up, serving `served`.
    pub(super) fn endpoint_that_went_down(served: &str) -> Endpoint {
        endpoint_of_kind_that_went_down(EndpointKind::OpenAi, served)
    }

    fn endpoint_of_kind_that_went_down(kind: EndpointKind, served: &str) -> Endpoint {
        let mut endpoint = Endpoint::for_test("went-down", kind, &dead_url(), "");
        endpoint.health = crate::types::EndpointHealth {
            state: crate::types::EndpointState::Reachable,
            checked_at: Some(1),
            detail: None,
            served_models: vec![served.to_string()],
        };
        Ad4mDb::with_global_instance(|db| db.insert_endpoint(&endpoint)).unwrap();
        endpoint
    }

    /// Waits until the stored health of `endpoint` is no longer `REACHABLE` (a re-check ran).
    pub(super) async fn rechecked(endpoint: &Endpoint) -> bool {
        for _ in 0..100 {
            let stored = Ad4mDb::with_global_instance(|db| db.get_endpoint(&endpoint.id))
                .unwrap()
                .unwrap();
            if stored.health.state != crate::types::EndpointState::Reachable {
                return true;
            }
            sleep(Duration::from_millis(50)).await;
        }
        false
    }

    // WE showed a model READY with its Ollama stopped: a failed `ai.prompt` left the status
    // to the 60 s health loop, where a failed `/v1` request re-checks the endpoint at once.
    #[tokio::test]
    async fn a_failed_prompt_re_checks_its_endpoint() {
        // Each chat client: a refused connection keeps its type, or nothing can tell it.
        for kind in [
            EndpointKind::OpenAi,
            EndpointKind::Ollama,
            EndpointKind::Anthropic,
        ] {
            let service = service();
            let endpoint = endpoint_of_kind_that_went_down(kind, "qwen3");
            let model_id = service
                .add_model(model_on(&endpoint, ModelType::Llm, "qwen3"))
                .await
                .unwrap();
            let task = service
                .add_task(
                    AITaskInput {
                        name: "t".into(),
                        model_id,
                        system_prompt: String::new(),
                        prompt_examples: vec![],
                        meta_data: None,
                    },
                    None,
                )
                .await
                .unwrap();

            assert!(service
                .prompt(task.task_id, "hi".into(), None)
                .await
                .is_err());
            assert!(rechecked(&endpoint).await, "{kind:?}: not re-checked");
        }
    }

    #[tokio::test]
    async fn a_failed_embed_re_checks_its_endpoint() {
        let service = service();
        let endpoint = endpoint_that_went_down("bge-m3");
        let model_id = service
            .add_model(model_on(&endpoint, ModelType::Embedding, "bge-m3"))
            .await
            .unwrap();

        assert!(service.embed(model_id, "text".into(), None).await.is_err());
        assert!(
            rechecked(&endpoint).await,
            "the endpoint was not re-checked"
        );
    }

    // `AIService::new` loads the stored models in a spawned task: a call that came before
    // the load got to its model was refused as "not loaded" (the interpretation LLM-E2E's
    // semantic dedup, embedding right after the service's start). `empty()` is a service
    // whose load has not run yet.
    #[tokio::test]
    async fn an_embed_before_the_starts_load_uses_the_stored_model() {
        Ad4mDb::init_global_instance(":memory:").expect("Ad4mDb to initialize");
        let mut upstream = mockito::Server::new_async().await;
        let embeddings = upstream
            .mock("POST", "/v1/embeddings")
            .with_body(r#"{"data":[{"index":0,"embedding":[1.0,0.0]}]}"#)
            .create_async()
            .await;
        let endpoint = saved_endpoint(EndpointKind::LlamaServer, &upstream.url());
        let input = model_on(&endpoint, ModelType::Embedding, "nomic-embed-text");
        Ad4mDb::with_global_instance(|db| db.add_model(&input)).unwrap();

        let service = AIService::empty();
        let result = service
            .embed(input.name.clone(), "text".into(), None)
            .await
            .unwrap();
        assert_eq!(result.embeddings, vec![1.0, 0.0]);
        embeddings.assert_async().await;
    }

    #[tokio::test]
    async fn a_task_before_the_starts_load_uses_the_stored_model() {
        Ad4mDb::init_global_instance(":memory:").expect("Ad4mDb to initialize");
        let mut upstream = mockito::Server::new_async().await;
        let completion = upstream
            .mock("POST", "/v1/chat/completions")
            .with_body(r#"{"choices":[{"message":{"content":"merci"}}]}"#)
            .create_async()
            .await;
        let endpoint = saved_endpoint(EndpointKind::LlamaServer, &upstream.url());
        let model_id = Ad4mDb::with_global_instance(|db| {
            db.add_model(&model_on(&endpoint, ModelType::Llm, "qwen3:8b"))
        })
        .unwrap();

        let service = AIService::empty();
        let task = service
            .add_task(
                AITaskInput {
                    name: "t".into(),
                    model_id,
                    system_prompt: String::new(),
                    prompt_examples: vec![],
                    meta_data: None,
                },
                None,
            )
            .await
            .unwrap();
        let answer = service
            .prompt(task.task_id, "thanks".into(), None)
            .await
            .unwrap();
        assert_eq!(answer.text, "merci");
        completion.assert_async().await;
    }

    // The wrapper cut a chat call to an endpoint with no timeout of its own at 300 s, where
    // the provider clients allow 600 s for a long prompt on a local model.
    #[tokio::test(start_paused = true)]
    async fn a_chat_call_runs_as_long_as_the_provider_client_allows_unless_the_endpoint_says() {
        use crate::types::{Endpoint, EndpointHealth, EndpointKind};
        use std::time::Duration;
        let mut endpoint = Endpoint {
            id: uuid::Uuid::new_v4().to_string(),
            name: "ollama".into(),
            kind: EndpointKind::Ollama,
            base_url: url::Url::parse("http://127.0.0.1:9932").unwrap(),
            api_key: crate::secret::Secret::new(""),
            capabilities: EndpointKind::Ollama.default_capabilities(),
            max_num_ctx: None,
            request_timeout_secs: None,
            max_concurrent: None,
            managed: false,
            health: EndpointHealth::default(),
        };
        let answer_after = |secs: u64| async move {
            tokio::time::sleep(Duration::from_secs(secs)).await;
            anyhow::Ok(())
        };

        let long = super::within_endpoint_limits(&endpoint, false, answer_after(590));
        assert!(long.await.is_ok(), "a 590 s answer is not cut");
        let too_long = super::within_endpoint_limits(&endpoint, false, answer_after(610));
        assert!(too_long.await.is_err());

        endpoint.request_timeout_secs = Some(10);
        let past_own = super::within_endpoint_limits(&endpoint, false, answer_after(20));
        assert!(past_own.await.is_err(), "the endpoint's own timeout wins");
    }
}

#[cfg(test)]
mod stream_ownership_tests {
    use super::*;
    use crate::agent::session::Principal;
    use crate::test_utils::MultiUserMode;

    fn stream_of(owner: Option<&str>) -> TranscriptionSession {
        TranscriptionSession::for_test(owner).0
    }

    // The operator's admin credential is not a JWT, so the old token decode refused it: in
    // multi-user mode it could open a stream but not feed or close it.
    #[test]
    fn in_multi_user_mode_the_session_decides_who_reaches_a_stream() {
        let _multi_user = MultiUserMode::on();
        let alice = RequestContext::user_for_test("did:key:alice", vec![]);
        let bob = RequestContext::user_for_test("did:key:bob", vec![]);
        let operator = RequestContext::operator_for_test();
        let app = RequestContext::app_for_test(vec![]);
        let anonymous = RequestContext::for_test(Principal::Anonymous);

        let alices = stream_of(Some("did:key:alice"));
        let main_agents = stream_of(None);
        let reaches = |stream, caller| AIService::verify_stream_ownership(stream, caller).is_ok();

        assert!(reaches(&alices, &alice), "a user reaches their own stream");
        assert!(!reaches(&alices, &bob), "not another user's");
        assert!(!reaches(&main_agents, &bob), "nor the main agent's");
        assert!(
            reaches(&alices, &operator),
            "the operator reaches any stream"
        );
        assert!(reaches(&main_agents, &operator));
        assert!(
            reaches(&main_agents, &app),
            "a grant on the main agent reaches the main agent's streams"
        );
        assert!(
            !reaches(&main_agents, &anonymous),
            "an anonymous caller reaches none"
        );
        assert!(!reaches(&alices, &anonymous));
    }

    // On dev a closed database panicked the check. The read error must not count as
    // single-user mode, which enforces no ownership: another user's stream would be reachable.
    #[test]
    fn a_closed_database_is_not_single_user_mode() {
        let bob = RequestContext::user_for_test("did:key:bob", vec![]);
        let alices = stream_of(Some("did:key:alice"));
        let _closed = crate::test_utils::DbClosed::now();
        assert!(AIService::verify_stream_ownership(&alices, &bob).is_err());
    }

    // An app on the main agent is not the operator: it reaches the main agent's streams, not
    // a user's, whatever id it knows. Feeding (`feed_transcription_stream`, both forms) and
    // closing (`close_transcription_stream`) all check this rule.
    #[test]
    fn a_main_agent_app_cannot_feed_or_close_a_users_stream() {
        let _multi_user = MultiUserMode::on();
        let alice = RequestContext::user_for_test("did:key:alice", vec![]);
        let operator = RequestContext::operator_for_test();
        let app =
            RequestContext::app_for_test(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]);
        let alices = stream_of(Some("did:key:alice"));
        let reaches = |caller| AIService::verify_stream_ownership(&alices, caller).is_ok();

        assert!(
            !reaches(&app),
            "an app on the main agent, even with every capability, reached a user's stream"
        );
        assert!(reaches(&alice), "the user reaches their own stream");
        assert!(reaches(&operator), "the operator reaches every stream");
    }

    // The feed and close paths themselves: a main-agent app is refused on a user's stream and
    // the stream stays open; the user then closes it.
    #[tokio::test]
    async fn feed_and_close_refuse_a_main_agent_app_on_a_users_stream() {
        let _multi_user = MultiUserMode::on();
        // No models and no cleanup task: only the stream map is used.
        let service = AIService::empty();
        let alice = RequestContext::user_for_test("did:key:alice", vec![]);
        let app =
            RequestContext::app_for_test(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]);
        // The stream's queue stays alive, as its worker's would: a feed and a close by its
        // owner reach it.
        let (session, mut queue) = TranscriptionSession::for_test(Some("did:key:alice"));
        let id = "alices-stream".to_string();
        service
            .transcription_streams
            .lock()
            .await
            .insert(id.clone(), session);

        assert!(service
            .feed_transcription_stream(&id, vec![0.0], &app)
            .await
            .is_err());
        assert!(service.close_transcription_stream(&id, &app).await.is_err());
        assert!(service.transcription_streams.lock().await.contains_key(&id));
        assert!(
            queue.try_recv().is_err(),
            "the app's samples reached the user's stream"
        );

        // The worker answers the user's utterance.
        let worker = tokio::spawn(async move {
            let utterance = queue.recv().await.expect("the user's utterance");
            assert_eq!(utterance.samples, vec![0.5]);
            let _ = utterance.done.send(Ok(()));
            queue
        });
        service
            .feed_transcription_stream(&id, vec![0.5], &alice)
            .await
            .expect("the user feeds their own stream");
        let mut queue = worker.await.unwrap();
        service
            .close_transcription_stream(&id, &alice)
            .await
            .expect("the user closes their own stream");
        assert!(!service.transcription_streams.lock().await.contains_key(&id));
        assert!(queue.recv().await.is_none(), "the close reached the stream");
    }
}

#[cfg(test)]
mod remote_stream_tests {
    use super::providers::audio::{AudioFile, RemoteTranscribe, TranscribeReply};
    use super::*;
    use crate::billing::test_seam;
    use crate::db::Ad4mDb;
    use crate::events::{Audience, Topic};
    use crate::pubsub::get_global_pubsub;

    /// An upstream that takes a millisecond per sample, answers `<samples> samples`, and
    /// fails an utterance of [`FAILS`] samples.
    struct Upstream;

    const FAILS: usize = 72_000;

    /// The first `samples` of the speech recording: speech, so the gate lets it through.
    fn utterance(samples: usize) -> Vec<f32> {
        transcription::speech_fixture()[..samples].to_vec()
    }

    #[async_trait::async_trait]
    impl RemoteTranscribe for Upstream {
        async fn transcribe(
            &self,
            model: &str,
            audio: AudioFile,
            fields: Vec<(String, String)>,
        ) -> Result<TranscribeReply> {
            assert_eq!(model, "remote-model");
            assert!(fields.is_empty());
            let samples = (audio.bytes.len() - 44) / 2;
            sleep(Duration::from_millis(samples as u64)).await;
            if samples == FAILS {
                return Err(providers::http::UpstreamStatus {
                    url: "http://upstream/v1/audio/transcriptions".into(),
                    status: reqwest::StatusCode::INTERNAL_SERVER_ERROR,
                    body: "boom".into(),
                    retry_after: None,
                }
                .into());
            }
            let text = format!("{samples} samples");
            Ok(TranscribeReply {
                body: text.clone().into_bytes(),
                text,
                content_type: "text/plain".into(),
            })
        }
    }

    async fn open(service: &AIService, agent_did: Option<&str>) -> String {
        let _ = Ad4mDb::init_global_instance(":memory:");
        service
            .open_remote_stream(
                "m".into(),
                "remote-model".into(),
                "e".into(),
                Arc::new(Upstream),
                agent_did.map(str::to_string),
                "did:key:owner".into(),
            )
            .await
    }

    #[tokio::test(start_paused = true)]
    async fn utterances_are_answered_in_the_order_they_were_fed() {
        let service = AIService::empty();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        // The first utterance takes longer upstream than the second.
        let (slow, fast) = tokio::join!(
            service.feed_transcription_stream(&id, utterance(78_000), &operator),
            service.feed_transcription_stream(&id, utterance(64_000), &operator),
        );
        slow.unwrap();
        fast.unwrap();
        assert_eq!(text.recv().await.unwrap(), "78000 samples");
        assert_eq!(text.recv().await.unwrap(), "64000 samples");
    }

    /// Moves the last activity of stream `id` back past the reaper's timeout.
    async fn backdate(service: &AIService, id: &str) {
        let streams = service.transcription_streams.lock().await;
        *streams[id].last_activity.lock().await =
            tokio::time::Instant::now() - Duration::from_secs(TRANSCRIPTION_TIMEOUT_SECS + 1);
    }

    async fn is_open(service: &AIService, id: &str) -> bool {
        service.transcription_streams.lock().await.contains_key(id)
    }

    // A slow upstream (a long utterance on a big model, or a server that stalls until the
    // request times out) kept a stream busy past the reaper's timeout, and the reaper closed
    // it mid-call: the next feed got "stream not found".
    #[tokio::test(start_paused = true)]
    async fn a_stream_waiting_for_its_upstream_is_not_idle_and_its_answer_is_activity() {
        let service = AIService::empty();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();

        let reaper = async {
            // The utterance is upstream (64 s), and was fed longer ago than the timeout.
            sleep(Duration::from_millis(100)).await;
            backdate(&service, &id).await;
            AIService::close_idle_streams(&service.transcription_streams).await;
            assert!(
                is_open(&service, &id).await,
                "the reaper closed a stream that was waiting for its upstream"
            );
        };
        let (fed, ()) = tokio::join!(
            service.feed_transcription_stream(&id, utterance(64_000), &operator),
            reaper
        );
        fed.unwrap();

        AIService::close_idle_streams(&service.transcription_streams).await;
        assert!(
            is_open(&service, &id).await,
            "a stream answered a moment ago is not idle"
        );
        service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .expect("the stream still takes utterances");

        backdate(&service, &id).await;
        AIService::close_idle_streams(&service.transcription_streams).await;
        assert!(
            !is_open(&service, &id).await,
            "a stream idle past the timeout is still closed"
        );
    }

    #[tokio::test(start_paused = true)]
    async fn a_feed_whose_caller_went_away_does_not_keep_its_stream_open() {
        let service = AIService::empty();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();
        // The caller gives up while the utterance is upstream.
        let gave_up = tokio::time::timeout(
            Duration::from_millis(100),
            service.feed_transcription_stream(&id, utterance(64_000), &operator),
        )
        .await;
        assert!(gave_up.is_err());

        backdate(&service, &id).await;
        AIService::close_idle_streams(&service.transcription_streams).await;
        assert!(!is_open(&service, &id).await);
    }

    // A feed set `last_activity` only when it started, and an endpoint answers an utterance
    // only when its transcript is done: the reaper closed a stream whose upstream took longer
    // than the idle timeout, and the next feed got `StreamNotFound`.
    #[tokio::test(start_paused = true)]
    async fn a_stream_is_not_idle_while_its_upstream_transcribes() {
        let service = AIService::empty();
        service.start_stream_reaper();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();

        // 78 s upstream, more than the idle timeout (30 s) and a reaper interval (5 s).
        service
            .feed_transcription_stream(&id, utterance(78_000), &operator)
            .await
            .unwrap();
        service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .expect("the stream is still open after a slow utterance");

        // Idle counts from the last answer: a stream nobody feeds is still closed.
        sleep(Duration::from_secs(
            TRANSCRIPTION_TIMEOUT_SECS + TRANSCRIPTION_CHECK_INTERVAL_SECS + 1,
        ))
        .await;
        assert!(
            !service.transcription_streams.lock().await.contains_key(&id),
            "an idle stream stayed open"
        );
    }

    #[tokio::test(start_paused = true)]
    async fn the_text_goes_to_the_owner_only() {
        let service = AIService::empty();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();
        let mut events = get_global_pubsub().await.subscribe_events();

        service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .unwrap();

        let event = loop {
            let event = events.recv().await.unwrap();
            if event.topic == Topic::AiTranscriptionText {
                break event;
            }
        };
        assert_eq!(
            event.audience,
            Audience::Dids(vec!["did:key:owner".to_string()])
        );
        assert_eq!(event.payload["streamId"], id.as_str());
        assert_eq!(event.payload["text"], "64000 samples");
    }

    // Not paused: the re-check is a real request to a dead port.
    #[tokio::test]
    async fn a_failed_utterance_re_checks_its_endpoint() {
        let service = AIService::empty();
        let _ = Ad4mDb::init_global_instance(":memory:");
        let endpoint = super::tests::endpoint_that_went_down("whisper");
        let client = providers::audio::OpenAiTranscribe::for_endpoint(&endpoint).unwrap();
        let id = service
            .open_remote_stream(
                "m".into(),
                "whisper".into(),
                endpoint.id.clone(),
                Arc::new(client),
                None,
                "did:key:owner".into(),
            )
            .await;

        let operator = RequestContext::operator_for_test();
        assert!(service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .is_err());
        assert!(
            super::tests::rechecked(&endpoint).await,
            "the endpoint was not re-checked"
        );
    }

    #[tokio::test(start_paused = true)]
    async fn an_upstream_failure_is_the_feeds_error_and_publishes_nothing() {
        let service = AIService::empty();
        let id = open(&service, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        let error = service
            .feed_transcription_stream(&id, utterance(FAILS), &operator)
            .await
            .unwrap_err();
        assert!(error.to_string().contains("failed (500"), "{error}");
        assert!(!error.to_string().contains("http://upstream"), "{error}");
        assert!(
            text.try_recv().is_err(),
            "a failed utterance published text"
        );

        // The stream carries on.
        service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .unwrap();
        assert_eq!(text.recv().await.unwrap(), "64000 samples");
    }

    #[tokio::test(start_paused = true)]
    async fn a_users_utterance_is_billed_once_and_a_closed_stream_takes_no_more() {
        let service = AIService::empty();
        let id = open(&service, Some("did:key:payer")).await;
        Ad4mDb::with_global_instance(|db| db.set_host_rates(&[("m".to_string(), 0.5)])).unwrap();
        test_seam::reset();
        test_seam::force_result(test_seam::ForcedResult::Success);
        let operator = RequestContext::operator_for_test();

        service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .unwrap();

        let calls = test_seam::calls();
        assert_eq!(calls.len(), 1, "{calls:?}");
        assert_eq!(calls[0].agent_did, "did:key:payer");
        assert_eq!(calls[0].operation, concat!("ai_", "transcription"));
        assert_eq!(calls[0].amount, 1.0, "2 words at 0.5");
        test_seam::reset();

        service
            .close_transcription_stream(&id, &operator)
            .await
            .unwrap();
        assert!(service
            .feed_transcription_stream(&id, vec![0.1; 7], &operator)
            .await
            .is_err());
    }

    // The credit check ran only when an utterance was fed. Commits queue (`/v1/realtime`
    // does not wait for one before the next), so a user with a few credits left could queue
    // any number of them, and each went upstream after the first bill emptied the account.
    #[tokio::test(start_paused = true)]
    async fn an_utterance_whose_user_has_no_credits_left_is_not_sent() {
        let service = AIService::empty();
        let id = open(&service, Some("did:key:broke")).await;
        Ad4mDb::with_global_instance(|db| {
            db.add_user("did:key:broke", Some("broke@example.com"), Some("password"))?;
            db.set_agent_credits("did:key:broke", 0.0)?;
            db.set_free_hosting_enabled(false)
        })
        .unwrap();
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        let error = service
            .feed_transcription_stream(&id, utterance(64_000), &operator)
            .await
            .unwrap_err();
        Ad4mDb::with_global_instance(|db| db.set_free_hosting_enabled(true)).unwrap();

        assert!(error.to_string().contains("credits"), "{error}");
        assert!(text.try_recv().is_err(), "the utterance was transcribed");
    }
}

/// A stream on a real HTTP upstream (mockito): the speech gate before the request, and the
/// text of a streaming upstream published piece by piece.
#[cfg(test)]
mod remote_stream_http_tests {
    use super::providers::audio::OpenAiTranscribe;
    use super::transcription::speech_fixture as speech;
    use super::*;
    use crate::billing::test_seam;
    use crate::db::Ad4mDb;
    use mockito::Matcher;

    /// Deterministic white noise at `level`: keyboard and fan noise, not a voice.
    fn noise(samples: usize, level: f32) -> Vec<f32> {
        let mut state = 0x2545_f491_u32;
        (0..samples)
            .map(|_| {
                state ^= state << 13;
                state ^= state >> 17;
                state ^= state << 5;
                (state as f32 / u32::MAX as f32 * 2.0 - 1.0) * level
            })
            .collect()
    }

    async fn open(
        service: &AIService,
        server: &mockito::ServerGuard,
        payer: Option<&str>,
    ) -> String {
        let _ = Ad4mDb::init_global_instance(":memory:");
        service
            .open_remote_stream(
                "m".into(),
                "remote-model".into(),
                "e".into(),
                Arc::new(OpenAiTranscribe::new(
                    "",
                    url::Url::parse(&server.url()).unwrap(),
                )),
                payer.map(str::to_string),
                "did:key:owner".into(),
            )
            .await
    }

    fn asks_to_stream(request: &mockito::Request) -> bool {
        request
            .utf8_lossy_body()
            .map(|body| body.contains("name=\"stream\"\r\n\r\ntrue"))
            .unwrap_or(false)
    }

    fn texts(rx: &mut tokio::sync::broadcast::Receiver<String>) -> Vec<String> {
        std::iter::from_fn(|| rx.try_recv().ok()).collect()
    }

    // dev scored every fed utterance with Silero (a window is speech above 0.6) and dropped
    // one with under a third of its 32 ms windows speech: silence, noise and a click never
    // reach the upstream, where a model without VAD makes up text for them.
    #[tokio::test]
    async fn silence_and_noise_are_not_sent_upstream() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("POST", "/v1/audio/transcriptions")
            .with_header("content-type", "application/json")
            .with_body(r#"{"text":"Thank you."}"#)
            .expect(0)
            .create_async()
            .await;
        let service = AIService::empty();
        let id = open(&service, &server, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        for utterance in [
            vec![0.0; 32_000],
            noise(32_000, 0.3),
            noise(32_000, 0.02),
            vec![0.1; 300],
        ] {
            service
                .feed_transcription_stream(&id, utterance, &operator)
                .await
                .expect("a dropped utterance is not an error");
        }
        mock.assert_async().await;
        assert!(texts(&mut text).is_empty());
    }

    #[tokio::test]
    async fn speech_is_sent_upstream() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("POST", "/v1/audio/transcriptions")
            .with_header("content-type", "application/json")
            .with_body(r#"{"text":"If you can read this, transcription is working."}"#)
            .expect(1)
            .create_async()
            .await;
        let service = AIService::empty();
        let id = open(&service, &server, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        service
            .feed_transcription_stream(&id, speech(), &operator)
            .await
            .unwrap();
        mock.assert_async().await;
        assert_eq!(
            texts(&mut text),
            vec!["If you can read this, transcription is working."]
        );
    }

    // dev published each segment as Whisper decoded it. An upstream that streams
    // (`stream=true`: speaches, OpenAI's gpt-4o-transcribe, vLLM) does the same here: each
    // delta is one `transcription-text`, and the words are billed once, from the whole text.
    #[tokio::test]
    async fn a_streaming_upstream_publishes_each_piece_as_it_is_decoded() {
        for (shape, sse) in [
            (
                "speaches / OpenAI",
                concat!(
                    "data: {\"type\":\"transcript.text.delta\",\"delta\":\"If you can read this,\"}\n\n",
                    "data: {\"type\":\"transcript.text.delta\",\"delta\":\" transcription is working.\"}\n\n",
                    "data: {\"type\":\"transcript.text.done\",\"text\":\"If you can read this, transcription is working.\"}\n\n",
                    "data: [DONE]\n\n",
                ),
            ),
            (
                "vLLM",
                concat!(
                    "data: {\"object\":\"transcription.chunk\",\"choices\":[{\"delta\":{\"content\":\"If you can read this,\"}}]}\n\n",
                    "data: {\"object\":\"transcription.chunk\",\"choices\":[{\"delta\":{\"content\":\" transcription is working.\"}}]}\n\n",
                    "data: [DONE]\n\n",
                ),
            ),
        ] {
            let mut server = mockito::Server::new_async().await;
            let mock = server
                .mock("POST", "/v1/audio/transcriptions")
                .match_body(Matcher::Regex("name=\"stream\"\r\n\r\ntrue".into()))
                .with_header("content-type", "text/event-stream")
                .with_body(sse)
                .expect(1)
                .create_async()
                .await;
            let service = AIService::empty();
            let id = open(&service, &server, Some("did:key:payer")).await;
            Ad4mDb::with_global_instance(|db| db.set_host_rates(&[("m".to_string(), 0.5)]))
                .unwrap();
            test_seam::reset();
            test_seam::force_result(test_seam::ForcedResult::Success);
            let operator = RequestContext::operator_for_test();
            let mut text = service
                .subscribe_transcription_text(&id, &operator)
                .await
                .unwrap();

            service
                .feed_transcription_stream(&id, speech(), &operator)
                .await
                .unwrap();
            mock.assert_async().await;
            assert_eq!(
                texts(&mut text),
                vec!["If you can read this,", " transcription is working."],
                "{shape}"
            );
            let calls = test_seam::calls();
            assert_eq!(calls.len(), 1, "{shape}: {calls:?}");
            assert_eq!(calls[0].amount, 4.0, "{shape}: 8 words at 0.5");
        }
    }

    // A piece that was only a space was not published, so a listener that joins the pieces
    // ran the words on each side of it together.
    #[tokio::test]
    async fn a_piece_that_is_only_spacing_is_published() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/v1/audio/transcriptions")
            .with_header("content-type", "text/event-stream")
            .with_body(concat!(
                "data: {\"type\":\"transcript.text.delta\",\"delta\":\"Hello\"}\n\n",
                "data: {\"type\":\"transcript.text.delta\",\"delta\":\" \"}\n\n",
                "data: {\"type\":\"transcript.text.delta\",\"delta\":\"world\"}\n\n",
                "data: [DONE]\n\n",
            ))
            .create_async()
            .await;
        let service = AIService::empty();
        let id = open(&service, &server, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();

        service
            .feed_transcription_stream(&id, speech(), &operator)
            .await
            .unwrap();
        assert_eq!(texts(&mut text).concat(), "Hello world");
    }

    // A server that takes `stream` and answers JSON anyway (nemo-speech's transcription
    // route, OpenAI's whisper-1) is answered per utterance, as before.
    #[tokio::test]
    async fn a_server_that_does_not_stream_is_answered_per_utterance() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("POST", "/v1/audio/transcriptions")
            .with_header("content-type", "application/json")
            .with_body(r#"{"text":"If you can read this, transcription is working."}"#)
            .expect(2)
            .create_async()
            .await;
        let service = AIService::empty();
        let id = open(&service, &server, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();
        for _ in 0..2 {
            service
                .feed_transcription_stream(&id, speech(), &operator)
                .await
                .unwrap();
        }
        mock.assert_async().await;
        assert_eq!(texts(&mut text).len(), 2);
    }

    // A server that refuses the field is asked again without it, and the stream does not
    // ask it again.
    #[tokio::test]
    async fn a_server_that_refuses_stream_is_asked_without_it_from_then_on() {
        let mut server = mockito::Server::new_async().await;
        let refused = server
            .mock("POST", "/v1/audio/transcriptions")
            .match_request(asks_to_stream)
            .with_status(422)
            .with_body(r#"{"detail":"stream: extra fields not permitted"}"#)
            .expect(1)
            .create_async()
            .await;
        let plain = server
            .mock("POST", "/v1/audio/transcriptions")
            .match_request(|request| !asks_to_stream(request))
            .with_header("content-type", "application/json")
            .with_body(r#"{"text":"If you can read this, transcription is working."}"#)
            .expect(2)
            .create_async()
            .await;
        let service = AIService::empty();
        let id = open(&service, &server, None).await;
        let operator = RequestContext::operator_for_test();
        let mut text = service
            .subscribe_transcription_text(&id, &operator)
            .await
            .unwrap();
        for _ in 0..2 {
            service
                .feed_transcription_stream(&id, speech(), &operator)
                .await
                .unwrap();
        }
        refused.assert_async().await;
        plain.assert_async().await;
        assert_eq!(texts(&mut text).len(), 2);
    }
}

#[cfg(test)]
mod stream_reaper_tests {
    use super::*;

    // D4: `global_instance()` hands out clones, and the clone `new()` gave the model load was
    // dropped moments after start. Dropping any clone used to stop the reaper, so an abandoned
    // stream lived until the process ended.
    #[tokio::test(start_paused = true)]
    async fn a_dropped_clone_does_not_stop_the_reaper() {
        let service = AIService::empty();
        service.start_stream_reaper();
        drop(service.clone());

        let (session, _queue) = TranscriptionSession::for_test(None);
        *session.last_activity.lock().await =
            tokio::time::Instant::now() - Duration::from_secs(TRANSCRIPTION_TIMEOUT_SECS + 1);
        service
            .transcription_streams
            .lock()
            .await
            .insert("abandoned".to_string(), session);

        sleep(Duration::from_secs(TRANSCRIPTION_CHECK_INTERVAL_SECS + 1)).await;
        assert!(
            service.transcription_streams.lock().await.is_empty(),
            "the reaper stopped when a clone of the service was dropped"
        );
    }
}

#[cfg(test)]
mod transcription_owner_tests {
    use super::transcription_stream_owner;
    use crate::agent::AgentContext;
    use crate::test_utils::{setup_agent, setup_wallet, MultiUserMode};

    // A stream whose owner did not resolve used to open with a null owner DID, and the event
    // filter delivers such text to every session.
    #[test]
    fn a_user_without_a_key_opens_no_stream() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let owner = AgentContext::managed("did:key:z6MkNoKeyStreamOwner".to_string());
        assert!(transcription_stream_owner(owner).is_err());
    }

    #[test]
    fn a_user_owns_their_stream_and_the_operator_owns_as_the_main_agent() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let user_did = crate::test_utils::create_test_user("stream.owner@example.org");
        let (agent_did, did) =
            transcription_stream_owner(AgentContext::managed(user_did.clone())).unwrap();
        assert_eq!(agent_did.as_deref(), Some(user_did.as_str()));
        assert_eq!(did, user_did);

        let (admin_agent, admin_did) =
            transcription_stream_owner(AgentContext::main_agent()).unwrap();
        assert!(admin_agent.is_none());
        assert_eq!(admin_did, crate::agent::did());
    }

    // An expired token opens no session, so the caller is refused before a transcription
    // handler runs and before a stream has an owner.
    #[test]
    fn a_caller_whose_token_expired_is_refused() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let token = crate::test_utils::expired_user_token("expired@example.org");
        let refused = crate::types::RequestContext::open(
            &token,
            &Some("the-admin-credential".into()),
            crate::agent::capabilities::ListenerReach::Network,
        );
        assert_eq!(
            refused.err(),
            Some(crate::agent::session::AuthError::Expired)
        );
    }
}

#[cfg(test)]
mod default_task_respawn_tests;
