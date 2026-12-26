use super::billing_amounts::speech_amount;
use super::errors::OpenAIError;
use super::realtime::pcm16_to_f32;
use super::types::*;
use crate::ai_service::estimate_token_count;
use crate::billing::BillingError;

// ---------------------------------------------------------------------------
// ChatMessageContent::flatten_to_text
// ---------------------------------------------------------------------------

#[test]
fn flatten_text_string() {
    let content = ChatMessageContent::Text("hello world".to_string());
    assert_eq!(content.flatten_to_text(), "hello world");
}

#[test]
fn flatten_text_parts() {
    let content = ChatMessageContent::Parts(vec![
        ContentPart::Text {
            text: "line one".to_string(),
        },
        ContentPart::ImageUrl {
            image_url: serde_json::json!({"url": "data:image/png;base64,..."}),
        },
        ContentPart::Text {
            text: "line two".to_string(),
        },
    ]);
    assert_eq!(content.flatten_to_text(), "line one\nline two");
}

#[test]
fn flatten_text_empty_parts() {
    let content = ChatMessageContent::Parts(vec![]);
    assert_eq!(content.flatten_to_text(), "");
}

// ---------------------------------------------------------------------------
// PromptInput::into_single
// ---------------------------------------------------------------------------

#[test]
fn prompt_input_single_string() {
    let input = PromptInput::One("hello".to_string());
    assert_eq!(input.into_single().unwrap(), "hello");
}

#[test]
fn prompt_input_single_element_vec() {
    let input = PromptInput::Many(vec!["hello".to_string()]);
    assert_eq!(input.into_single().unwrap(), "hello");
}

#[test]
fn prompt_input_multi_element_vec_rejected() {
    let input = PromptInput::Many(vec!["a".to_string(), "b".to_string()]);
    assert!(input.into_single().is_err());
}

#[test]
fn prompt_input_empty_vec_rejected() {
    let input = PromptInput::Many(vec![]);
    assert!(input.into_single().is_err());
}

// ---------------------------------------------------------------------------
// EmbeddingInput::into_vec
// ---------------------------------------------------------------------------

#[test]
fn embedding_input_single() {
    let input = EmbeddingInput::One("text".to_string());
    assert_eq!(input.into_vec(), vec!["text".to_string()]);
}

#[test]
fn embedding_input_batch() {
    let input = EmbeddingInput::Many(vec!["a".to_string(), "b".to_string()]);
    assert_eq!(input.into_vec(), vec!["a".to_string(), "b".to_string()]);
}

// ---------------------------------------------------------------------------
// Error envelope serialization
// ---------------------------------------------------------------------------

#[test]
fn error_envelope_format() {
    let err = OpenAIError::invalid_request("bad input");
    let body = serde_json::to_value(&err).unwrap();
    let error = &body["error"];
    assert_eq!(error["message"], "bad input");
    assert_eq!(error["type"], "invalid_request_error");
    assert_eq!(error["code"], "invalid_request");
    assert!(error["param"].is_null());
}

#[test]
fn insufficient_quota_error() {
    let err = OpenAIError::insufficient_quota("no credits");
    assert_eq!(err.status, axum::http::StatusCode::TOO_MANY_REQUESTS);
    let body = serde_json::to_value(&err).unwrap();
    assert_eq!(body["error"]["code"], "insufficient_quota");
}

// ---------------------------------------------------------------------------
// Type deserialization
// ---------------------------------------------------------------------------

#[test]
fn chat_completion_request_minimal() {
    let json = serde_json::json!({
        "model": "gpt-4",
        "messages": [
            {"role": "user", "content": "Hello"}
        ]
    });
    let req: ChatCompletionRequest = serde_json::from_value(json).unwrap();
    assert_eq!(req.model, "gpt-4");
    assert!(!req.stream);
    assert_eq!(req.messages.len(), 1);
}

#[test]
fn chat_completion_request_with_parts() {
    let json = serde_json::json!({
        "model": "gpt-4",
        "messages": [{
            "role": "user",
            "content": [
                {"type": "text", "text": "describe this"},
                {"type": "image_url", "image_url": {"url": "https://example.com/img.png"}}
            ]
        }]
    });
    let req: ChatCompletionRequest = serde_json::from_value(json).unwrap();
    assert_eq!(
        req.messages[0].content.as_ref().unwrap().flatten_to_text(),
        "describe this"
    );
}

#[test]
fn completion_request_string_prompt() {
    let json = serde_json::json!({
        "model": "davinci",
        "prompt": "Once upon a time"
    });
    let req: CompletionRequest = serde_json::from_value(json).unwrap();
    assert_eq!(req.prompt.into_single().unwrap(), "Once upon a time");
}

#[test]
fn completion_request_array_prompt() {
    let json = serde_json::json!({
        "model": "davinci",
        "prompt": ["hello"]
    });
    let req: CompletionRequest = serde_json::from_value(json).unwrap();
    assert_eq!(req.prompt.into_single().unwrap(), "hello");
}

#[test]
fn embedding_request_with_encoding_format() {
    let json = serde_json::json!({
        "model": "text-embedding-ada-002",
        "input": "search query",
        "encoding_format": "float"
    });
    let req: EmbeddingRequest = serde_json::from_value(json).unwrap();
    assert_eq!(req.encoding_format.as_deref(), Some("float"));
}

#[test]
fn embedding_request_without_encoding_format() {
    let json = serde_json::json!({
        "model": "text-embedding-ada-002",
        "input": "search query"
    });
    let req: EmbeddingRequest = serde_json::from_value(json).unwrap();
    assert!(req.encoding_format.is_none());
}

#[test]
fn speech_request_deser() {
    let json = serde_json::json!({
        "model": "tts-1",
        "input": "Hello world",
        "voice": "nova",
        "speed": 1.5
    });
    let req: SpeechRequest = serde_json::from_value(json).unwrap();
    assert_eq!(req.model, "tts-1");
    assert_eq!(req.voice.as_deref(), Some("nova"));
    assert_eq!(req.speed, Some(1.5));
}

// ---------------------------------------------------------------------------
// pcm16_to_f32
// ---------------------------------------------------------------------------

#[test]
fn pcm16_to_f32_roundtrip() {
    let samples: Vec<i16> = vec![0, i16::MAX, i16::MIN, 1000, -1000];
    let bytes: Vec<u8> = samples.iter().flat_map(|s| s.to_le_bytes()).collect();
    let result = pcm16_to_f32(&bytes);
    assert_eq!(result.len(), 5);
    assert!((result[0] - 0.0).abs() < 1e-6);
    assert!((result[1] - 1.0).abs() < 1e-5);
    assert!(result[2] < -0.999);
    assert!((result[3] - 1000.0 / i16::MAX as f32).abs() < 1e-5);
}

#[test]
fn pcm16_to_f32_empty() {
    assert!(pcm16_to_f32(&[]).is_empty());
}

#[test]
fn pcm16_to_f32_odd_byte_dropped() {
    let bytes = 500_i16.to_le_bytes().to_vec();
    let mut with_trailing = bytes.clone();
    with_trailing.push(0xFF);
    assert_eq!(pcm16_to_f32(&with_trailing).len(), 1);
}

// ---------------------------------------------------------------------------
// Optional ChatMessage.content
// ---------------------------------------------------------------------------

#[test]
fn chat_message_null_content() {
    let json = serde_json::json!({
        "role": "assistant",
        "content": null
    });
    let msg: ChatMessage = serde_json::from_value(json).unwrap();
    assert!(msg.content.is_none());
}

#[test]
fn chat_message_missing_content() {
    let json = serde_json::json!({
        "role": "assistant"
    });
    let msg: ChatMessage = serde_json::from_value(json).unwrap();
    assert!(msg.content.is_none());
}

// ---------------------------------------------------------------------------
// PromptInput error messages
// ---------------------------------------------------------------------------

#[test]
fn prompt_input_empty_vs_batch_distinct_errors() {
    let empty_err = PromptInput::Many(vec![]).into_single().unwrap_err();
    let batch_err = PromptInput::Many(vec!["a".into(), "b".into()])
        .into_single()
        .unwrap_err();
    assert_ne!(empty_err, batch_err);
    assert!(empty_err.contains("empty"));
    assert!(batch_err.contains("Batch"));
}

// ---------------------------------------------------------------------------
// Billing: estimate_token_count
// ---------------------------------------------------------------------------
//
// Locks in the current (chars + 3) / 4 formula that feeds every prompt bill
// amount downstream. Materially wrong for non-Latin scripts / code / JSON
// (see the TODO on the function itself), but that inaccuracy is what
// EVERY currently-produced bill uses — a silent change here changes what
// users pay, so pin it explicitly.
// ---------------------------------------------------------------------------

#[test]
fn estimate_token_count_empty() {
    assert_eq!(estimate_token_count(""), 0);
}

#[test]
fn estimate_token_count_rounds_up() {
    // 1 char → ceil(1/4) = 1
    assert_eq!(estimate_token_count("a"), 1);
    // 4 chars → exact bucket
    assert_eq!(estimate_token_count("abcd"), 1);
    // 5 chars → ceil(5/4) = 2
    assert_eq!(estimate_token_count("abcde"), 2);
}

#[test]
fn estimate_token_count_hundred_chars() {
    assert_eq!(estimate_token_count(&"a".repeat(100)), 25);
}

#[test]
fn estimate_token_count_counts_unicode_scalars_not_bytes() {
    // Non-Latin scripts: this is where the "4 chars per token" heuristic
    // is materially wrong (see the TODO). Test asserts scalar-count
    // behavior, NOT byte count, so if someone accidentally switches to
    // .len() (bytes) we catch it — that would over-count multi-byte
    // chars and quietly over-bill non-English users even further.
    let cjk = "中文测试"; // 4 scalars, 12 UTF-8 bytes
    assert_eq!(estimate_token_count(cjk), 1);
    assert_eq!(cjk.len(), 12); // sanity check on our fixture
}

// ---------------------------------------------------------------------------
// Billing: per-endpoint amount formulas
// ---------------------------------------------------------------------------
//
// Handler-level formulas in `billing_amounts` are pinned here so a silent
// change to billing math is caught before it hits production.
// (Chat — streaming and non-streaming — and embeddings are billed by
// `AIService` via host_rates; see `stream_completion_bills_once_on_success`.)
// ---------------------------------------------------------------------------

#[test]
fn speech_amount_per_thousand_chars() {
    // Empty → floored at 1.0.
    assert!((speech_amount(0) - 1.0).abs() < f64::EPSILON);
    // Below 1000 chars → floored at 1.0.
    assert!((speech_amount(50) - 1.0).abs() < f64::EPSILON);
    assert!((speech_amount(999) - 1.0).abs() < f64::EPSILON);
    // At 1000 chars → 1.0 exact (floor doesn't kick in).
    assert!((speech_amount(1000) - 1.0).abs() < f64::EPSILON);
    // Above → linear.
    assert!((speech_amount(2500) - 2.5).abs() < 1e-12);
    assert!((speech_amount(10_000) - 10.0).abs() < f64::EPSILON);
}

// ---------------------------------------------------------------------------
// Billing: From<BillingError> for OpenAIError
// ---------------------------------------------------------------------------
//
// The whole handler stack relies on `bill_compute(...)?` for error
// propagation via this conversion. If it drifts — wrong status, wrong
// error code, wrong wire message shape — SDK clients that key their retry
// logic off HTTP 429 / `insufficient_quota` silently break.
// ---------------------------------------------------------------------------

#[test]
fn billing_error_insufficient_credits_maps_to_429_quota() {
    let err: OpenAIError = BillingError::InsufficientCredits.into();
    assert_eq!(err.status, axum::http::StatusCode::TOO_MANY_REQUESTS);
    let body = serde_json::to_value(&err).unwrap();
    assert_eq!(body["error"]["type"], "insufficient_quota");
    assert_eq!(body["error"]["code"], "insufficient_quota");
    assert_eq!(body["error"]["message"], "Insufficient compute credits");
    assert!(body["error"]["param"].is_null());
}

#[test]
fn billing_error_user_not_found_maps_to_500_internal() {
    let err: OpenAIError = BillingError::UserNotFound("alice@x".into()).into();
    assert_eq!(err.status, axum::http::StatusCode::INTERNAL_SERVER_ERROR);
    let body = serde_json::to_value(&err).unwrap();
    assert_eq!(body["error"]["type"], "server_error");
    // The specific user email must NOT leak in the client-facing body —
    // the raw error message is only logged, the response gets a generic
    // "Billing operation failed" string.
    let msg = body["error"]["message"].as_str().unwrap();
    assert!(
        !msg.contains("alice@x"),
        "user email leaked to client: {msg}"
    );
    assert_eq!(msg, "Billing operation failed");
}

#[test]
fn billing_error_other_maps_to_500_internal() {
    let err: OpenAIError = BillingError::Other(anyhow::anyhow!("db offline")).into();
    assert_eq!(err.status, axum::http::StatusCode::INTERNAL_SERVER_ERROR);
    let body = serde_json::to_value(&err).unwrap();
    assert_eq!(body["error"]["type"], "server_error");
    // Same redaction rule — details go to the log, generic string to client.
    let msg = body["error"]["message"].as_str().unwrap();
    assert!(!msg.contains("db offline"), "internal detail leaked: {msg}");
    assert_eq!(msg, "Billing operation failed");
}

#[test]
fn billing_error_conversion_is_terminal_via_question_mark() {
    // Simulates the exact call-site shape used in every handler:
    //     bill_compute(...)? → returns OpenAIError automatically.
    // If BillingError implements Display in a way that changes the
    // OpenAIError message we constructed above, this catches it too.
    fn handler() -> Result<(), OpenAIError> {
        Err::<(), BillingError>(BillingError::InsufficientCredits)?;
        Ok(())
    }
    let err = handler().unwrap_err();
    assert_eq!(err.status, axum::http::StatusCode::TOO_MANY_REQUESTS);
    let body = serde_json::to_value(&err).unwrap();
    assert_eq!(body["error"]["code"], "insufficient_quota");
}

// ---------------------------------------------------------------------------
// Billing: behavioural guarantees via the cfg(test) counter seam in
// crate::billing::test_seam. These replace the earlier source-string-scan
// tests, which asserted spelling rather than behaviour.
//
// The counter is thread-local and recorded at the top of bill_compute()
// BEFORE any early return, so tests can drive real handler code paths
// and see exactly which bill_compute calls the handler makes,
// independent of DB / free-hosting state.
//
// Tests that need to exercise the full handler mount an axum router
// with only openai_compat routes and send requests via tower::ServiceExt.
// AIService::global_instance() is not initialised in the test binary, so
// requests that reach the AIService boundary get a 500 back — which is
// fine, because the billing invariants we're testing (does the HANDLER
// call bill_compute? with what label? how many times?) are observable
// BEFORE AIService is hit.
// ---------------------------------------------------------------------------

use crate::api::auth::AppState;
use crate::billing::test_seam;
use axum::{
    body::Body,
    http::{Request, StatusCode},
    Router,
};
use http_body_util::BodyExt;
use tower::ServiceExt;

/// Admin-credential token used by all handler-driven tests. Sending this
/// as `Authorization: Bearer <token>` opens an operator session with
/// ALL_CAPABILITY without hitting Ad4mDb for the capability lookup itself.
/// The handlers still read Ad4mDb (free hosting, credits, models), so we
/// initialise an in-memory DB once per test binary. See init_test_db().
const TEST_ADMIN_TOKEN: &str = "marvin-test-admin-credential";

/// Initialise Ad4mDb with an in-memory sqlite once per test binary.
/// Idempotent, poison-safe: if a previous test panicked while holding
/// the DB mutex, we clear the poison and reinstall.
///
/// Called from every handler-driven test (via router_and_db()) because
/// the handlers read Ad4mDb before they reach the AIService boundary.
fn init_test_db() {
    use std::sync::Once;
    static ONCE: Once = Once::new();
    ONCE.call_once(|| {
        // If a prior init attempt panicked, the mutex may be poisoned.
        // Recover by taking the poisoned inner value.
        let arc = crate::db::Ad4mDb::global_instance();
        let guard = match arc.lock() {
            Ok(g) => g,
            Err(poisoned) => poisoned.into_inner(),
        };
        if guard.is_none() {
            // Direct construction is not exposed; use the public init
            // helper by dropping the guard first.
            drop(guard);
            let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
        }
    });
}

/// Build a router with only the /v1 openai_compat routes for testing.
/// AIService is not initialised, so any endpoint that reaches
/// `AIService::global_instance()` returns 500 — but tests here only
/// assert on things observable BEFORE that boundary (billing, auth,
/// validation, error envelope shape).
///
/// Also initialises an in-memory Ad4mDb the first time it is called.
fn test_router() -> Router {
    init_test_db();
    let state = AppState {
        admin_credential: Some(TEST_ADMIN_TOKEN.into()),
    };
    super::router::router().with_state(state)
}

fn post_json(uri: &str, body: serde_json::Value) -> Request<Body> {
    Request::builder()
        .uri(uri)
        .method("POST")
        .header("content-type", "application/json")
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from(body.to_string()))
        .unwrap()
}

async fn body_bytes(resp: axum::response::Response) -> Vec<u8> {
    resp.into_body()
        .collect()
        .await
        .expect("collect body")
        .to_bytes()
        .to_vec()
}

async fn body_json(resp: axum::response::Response) -> serde_json::Value {
    let bytes = body_bytes(resp).await;
    serde_json::from_slice(&bytes).unwrap_or_else(|e| {
        panic!(
            "response body was not JSON: {e}\n---body---\n{}",
            String::from_utf8_lossy(&bytes)
        )
    })
}

/// 44-byte RIFF/WAVE header + `n_samples` × 2 bytes of PCM silence.
/// 16 kHz mono s16le — matches what decode_pcm_wav expects.
fn tiny_wav_16khz_mono(n_samples: usize) -> Vec<u8> {
    let byte_rate: u32 = 16000 * 2;
    let data_size: u32 = (n_samples * 2) as u32;
    let riff_size: u32 = 36 + data_size;
    let mut w = Vec::with_capacity(44 + n_samples * 2);
    w.extend_from_slice(b"RIFF");
    w.extend_from_slice(&riff_size.to_le_bytes());
    w.extend_from_slice(b"WAVEfmt ");
    w.extend_from_slice(&16u32.to_le_bytes()); // fmt chunk size
    w.extend_from_slice(&1u16.to_le_bytes()); // PCM
    w.extend_from_slice(&1u16.to_le_bytes()); // mono
    w.extend_from_slice(&16000u32.to_le_bytes()); // sample rate
    w.extend_from_slice(&byte_rate.to_le_bytes());
    w.extend_from_slice(&2u16.to_le_bytes()); // block align
    w.extend_from_slice(&16u16.to_le_bytes()); // bits per sample
    w.extend_from_slice(b"data");
    w.extend_from_slice(&data_size.to_le_bytes());
    for _ in 0..n_samples {
        w.extend_from_slice(&0i16.to_le_bytes());
    }
    w
}

// ---------------------------------------------------------------------------
// Seam self-test — proves the counter records what it should before any
// real handler-integration test relies on it.
// ---------------------------------------------------------------------------

#[test]
fn seam_records_calls_and_resets() {
    test_seam::reset();
    assert_eq!(test_seam::call_count(), 0);

    test_seam::force_result(test_seam::ForcedResult::Success);
    let _ = crate::billing::bill_compute("did:key:a", 1.5, "ai_prompt", Some("v1/chat"));
    let _ = crate::billing::bill_compute("did:key:a", 3.0, "ai_tts", None);

    let calls = test_seam::calls();
    assert_eq!(calls.len(), 2);
    assert_eq!(calls[0].agent_did, "did:key:a");
    assert_eq!(calls[0].amount, 1.5);
    assert_eq!(calls[0].operation, "ai_prompt");
    assert_eq!(calls[0].summary.as_deref(), Some("v1/chat"));
    assert_eq!(calls[1].amount, 3.0);
    assert_eq!(calls[1].operation, "ai_tts");

    test_seam::reset();
    assert_eq!(test_seam::call_count(), 0);
}

#[test]
fn seam_can_force_insufficient_credits() {
    test_seam::reset();
    test_seam::force_result(test_seam::ForcedResult::InsufficientCredits);

    let r = crate::billing::bill_compute("did:key:x", 1.0, "ai_prompt", None);
    assert!(matches!(r, Err(BillingError::InsufficientCredits)));

    // Even a forced-error call is still counted — that's the whole point:
    // "how many times did the handler ATTEMPT to bill?"
    assert_eq!(test_seam::call_count(), 1);
    test_seam::reset();
}

// ---------------------------------------------------------------------------
// Regression guard for round-1 finding #2: /v1/audio/transcriptions
// double-billed (once at the handler, once in the transcription worker).
//
// Transcription is billed in one function, `ai_service::transcription::
// bill_transcription`, once per transcript (`transcription_is_billed_in_one_place`
// pins that). The handler calls it after the upstream answered: a request
// that never reaches the upstream bills nothing, and the main agent (the
// admin credential here) pays nothing.
// ---------------------------------------------------------------------------

/// A minimal multipart body: `model`, a tiny WAV file, and `fields`.
fn tiny_multipart_transcription(model: &str, fields: &[(&str, &str)]) -> (String, Vec<u8>) {
    let boundary = "----marvin-test-boundary-12345";
    let mut body: Vec<u8> = Vec::new();
    for (name, value) in std::iter::once(("model", model)).chain(fields.iter().copied()) {
        body.extend_from_slice(
            format!(
                "--{boundary}\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{value}\r\n"
            )
            .as_bytes(),
        );
    }
    // file field with a minimal 16 kHz mono WAV (44-byte header + 32 samples of silence)
    let wav = tiny_wav_16khz_mono(32);
    body.extend_from_slice(
        format!(
            "--{b}\r\n\
             Content-Disposition: form-data; name=\"file\"; filename=\"a.wav\"\r\n\
             Content-Type: audio/wav\r\n\r\n",
            b = boundary
        )
        .as_bytes(),
    );
    body.extend_from_slice(&wav);
    body.extend_from_slice(b"\r\n");
    // terminator
    body.extend_from_slice(format!("--{b}--\r\n", b = boundary).as_bytes());
    (format!("multipart/form-data; boundary={boundary}"), body)
}

#[tokio::test]
async fn transcriptions_handler_does_not_bill() {
    test_seam::reset();
    let (ct, body) = tiny_multipart_transcription("whisper-1", &[]);
    let req = Request::builder()
        .uri("/audio/transcriptions")
        .method("POST")
        .header("content-type", ct)
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from(body))
        .unwrap();

    let _ = test_router().oneshot(req).await.unwrap();

    // No model `whisper-1`: the request never reached an upstream, so nothing
    // was transcribed and nothing may be billed.
    let calls = test_seam::calls();
    assert!(
        calls.is_empty(),
        "regression: /v1/audio/transcriptions handler called bill_compute {} time(s): {calls:?}\n\
         Transcription is billed once per transcript, in \
         ai_service::transcription::bill_transcription. See round-1 review finding #2.",
        calls.len()
    );
    test_seam::reset();
}

/// A transcription model named `name` on an endpoint for the OpenAI-shaped audio server at
/// `url`, served upstream as `remote`.
///
/// Its key is unique: mockito hands out pooled servers, so an endpoint another test left in
/// the shared database can sit at this URL, and one with the same key would be refused.
fn transcription_model_on(url: &str, name: &str, remote: &str) {
    let endpoint = crate::types::Endpoint::for_test(
        &format!("{name}-endpoint"),
        crate::types::EndpointKind::OpenAiAudio,
        url,
        &format!("{name}-key"),
    );
    crate::db::Ad4mDb::with_global_instance(|db| {
        db.insert_endpoint(&endpoint)?;
        db.add_model(&crate::types::ModelInput {
            name: name.to_string(),
            model_type: crate::types::ModelType::Transcription,
            endpoint_id: endpoint.id.clone(),
            remote_model: remote.to_string(),
            native_tools: None,
        })
    })
    .expect("the model is added");
}

fn transcription_request(model: &str, fields: &[(&str, &str)]) -> Request<Body> {
    let (ct, body) = tiny_multipart_transcription(model, fields);
    Request::builder()
        .uri("/audio/transcriptions")
        .method("POST")
        .header("content-type", ct)
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from(body))
        .unwrap()
}

#[tokio::test]
async fn transcriptions_pass_through_to_the_models_endpoint() {
    use mockito::Matcher;
    let router = test_router();
    let mut upstream = mockito::Server::new_async().await;
    let name = format!("stt-{}", uuid::Uuid::new_v4());
    transcription_model_on(&upstream.url(), &name, "parakeet-tdt-0.6b-v3");
    let srt = "1\n00:00:00,000 --> 00:00:01,000\nhello there\n";
    let mock = upstream
        .mock("POST", "/v1/audio/transcriptions")
        .match_body(Matcher::AllOf(vec![
            Matcher::Regex("name=\"model\"\r\n\r\nparakeet-tdt-0.6b-v3\r\n".into()),
            Matcher::Regex("name=\"response_format\"\r\n\r\nsrt\r\n".into()),
            Matcher::Regex("filename=\"a.wav\"".into()),
        ]))
        .with_status(200)
        .with_header("content-type", "application/x-subrip")
        .with_body(srt)
        .create_async()
        .await;

    let resp = router
        .oneshot(transcription_request(&name, &[("response_format", "srt")]))
        .await
        .unwrap();

    mock.assert_async().await;
    assert_eq!(resp.status(), StatusCode::OK);
    assert_eq!(resp.headers()["content-type"], "application/x-subrip");
    assert_eq!(body_bytes(resp).await, srt.as_bytes());
}

#[tokio::test]
async fn a_failing_upstream_is_a_gateway_error_that_names_no_endpoint() {
    let router = test_router();
    let mut upstream = mockito::Server::new_async().await;
    let name = format!("stt-{}", uuid::Uuid::new_v4());
    transcription_model_on(&upstream.url(), &name, "m");
    upstream
        .mock("POST", "/v1/audio/transcriptions")
        .with_status(500)
        .with_body("internal")
        .create_async()
        .await;

    let resp = router
        .clone()
        .oneshot(transcription_request(&name, &[]))
        .await
        .unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_GATEWAY);
    let body = body_json(resp).await;
    assert_eq!(body["error"]["code"], "upstream_error");
    assert!(!body.to_string().contains(&upstream.url()), "{body}");

    upstream.reset();
    upstream
        .mock("POST", "/v1/audio/transcriptions")
        .with_status(400)
        .with_body(r#"{"error":{"message":"unsupported audio"}}"#)
        .create_async()
        .await;
    let resp = router
        .oneshot(transcription_request(&name, &[]))
        .await
        .unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_REQUEST);
    let body = body_json(resp).await;
    assert!(body["error"]["message"]
        .as_str()
        .unwrap()
        .contains("unsupported audio"));
}

// ---------------------------------------------------------------------------
// Per-endpoint operation-label + amount contract.
//
// Handler-driven router tests can't reach the billing path for speech
// end-to-end here because the handler gates billing on the request's
// user (`auth.user_did()`), which requires a user session — a user JWT
// and a user key in the Wallet (heavy). The admin credential token used
// by the router tests deliberately bypasses that path.
//
// The contract we care about is instead covered by three layered
// assertions elsewhere in this file:
//
//   1. `speech_amount_per_thousand_chars` (pure unit) pins the exact
//      amount formula the speech handler uses.
//   2. `insufficient_quota_error` + `handler_shape_bill_compute_question_mark_propagates_insufficient_credits`
//      (pre-existing) pin the From<BillingError> for OpenAIError
//      conversion at 429 with the insufficient_quota code.
//   3. `seam_records_calls_and_resets` proves the seam records what
//      the handler would call — so if a live handler ever runs against
//      the seam (e.g. in a future e2e binary with Wallet+DB), the
//      assertions above compose.
//
// The transcription "handler MUST NOT bill" invariant IS driven
// end-to-end below — the transcriptions handler doesn't gate its
// (deliberately absent) bill on the request's user, so a router
// request with any token exercises the code path far enough to prove
// the invariant.
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// /v1 API surface — OpenAI-shape contract tests.
//
// These drive the axum router end-to-end (short of AIService) and
// assert that the wire responses match what an OpenAI client expects:
//   - error envelope shape { "error": { "message", "type", "param", "code" } }
//   - correct status codes for invalid input, missing fields, bad content-type
//   - JSON parse errors → 400, not 500
// AIService-dependent paths (successful chat completions, transcriptions
// producing text, etc.) require a live AIService and are covered by
// existing integration tests in tests/js.
// ---------------------------------------------------------------------------

#[tokio::test]
async fn chat_completions_invalid_json_returns_400() {
    test_seam::reset();
    let req = Request::builder()
        .uri("/chat/completions")
        .method("POST")
        .header("content-type", "application/json")
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from("{not valid json"))
        .unwrap();

    let resp = test_router().oneshot(req).await.unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_REQUEST);
    // No bill_compute call should have happened for a request that
    // failed to even parse.
    assert_eq!(test_seam::call_count(), 0);
    test_seam::reset();
}

#[tokio::test]
async fn embeddings_invalid_json_returns_400() {
    test_seam::reset();
    let req = Request::builder()
        .uri("/embeddings")
        .method("POST")
        .header("content-type", "application/json")
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from("{"))
        .unwrap();

    let resp = test_router().oneshot(req).await.unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_REQUEST);
    assert_eq!(test_seam::call_count(), 0);
    test_seam::reset();
}

// A `Held` tenant's token reaches the embeddings route: the request stops at the session's
// tenant gate, before the handler bills or calls a provider. Once the tenant is active, the
// same token passes the gate.
#[tokio::test]
async fn embeddings_refuse_a_held_tenant_before_any_ai_work() {
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let router = test_router();
    crate::config::set_global_config(crate::config::Ad4mConfig::default());
    let email = format!("held.embed.{}@example.org", uuid::Uuid::new_v4());
    let did = crate::test_utils::create_test_user(&email);
    let token = crate::user_management::generate_user_jwt(&email, "test").unwrap();
    let db = crate::db_backend::db_backend();
    let held = crate::db::TenantRow {
        id: format!("t-{did}"),
        did_scid: format!("did:scid:coasys:1:{did}"),
        device_key_name: Some(format!("user:{did}")),
        device_did: Some(did.clone()),
        state: "held".into(),
        joined_via: "\"anyone\"".into(),
        created_at: 10,
        activated_at: Some(11),
        detached_at: None,
        pending_expires_at: None,
        moving_to: None,
    };
    db.insert_tenant(&held).unwrap();
    let embed = || {
        Request::builder()
            .uri("/embeddings")
            .method("POST")
            .header("content-type", "application/json")
            .header("authorization", format!("Bearer {token}"))
            .body(Body::from(
                serde_json::json!({ "model": "m", "input": "t" }).to_string(),
            ))
            .unwrap()
    };

    test_seam::reset();
    let resp = router.clone().oneshot(embed()).await.unwrap();
    assert_eq!(resp.status(), StatusCode::FORBIDDEN);
    let body = String::from_utf8(body_bytes(resp).await).unwrap();
    assert!(body.contains("not-admitted"), "{body}");
    assert_eq!(test_seam::call_count(), 0, "a held tenant was billed");

    let mut active = held.clone();
    active.state = "active".into();
    assert!(db.transition_tenant(&held.id, &["held"], &active).unwrap());
    let resp = router.oneshot(embed()).await.unwrap();
    assert_ne!(resp.status(), StatusCode::FORBIDDEN);
    test_seam::reset();
}

#[tokio::test]
async fn transcriptions_missing_model_returns_400() {
    test_seam::reset();
    // Multipart with only the file field, no model → handler must 400.
    let boundary = "----marvin-test-nomdl";
    let wav = tiny_wav_16khz_mono(16);
    let mut body: Vec<u8> = Vec::new();
    body.extend_from_slice(
        format!(
            "--{b}\r\n\
             Content-Disposition: form-data; name=\"file\"; filename=\"a.wav\"\r\n\
             Content-Type: audio/wav\r\n\r\n",
            b = boundary
        )
        .as_bytes(),
    );
    body.extend_from_slice(&wav);
    body.extend_from_slice(b"\r\n");
    body.extend_from_slice(format!("--{b}--\r\n", b = boundary).as_bytes());

    let req = Request::builder()
        .uri("/audio/transcriptions")
        .method("POST")
        .header(
            "content-type",
            format!("multipart/form-data; boundary={boundary}"),
        )
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from(body))
        .unwrap();

    let resp = test_router().oneshot(req).await.unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_REQUEST);
    let body = body_json(resp).await;
    // OpenAI-shape error envelope
    assert!(body["error"]["message"].is_string());
    assert!(body["error"]["type"].is_string());
    // Must NOT bill for a request that failed validation.
    assert_eq!(test_seam::call_count(), 0);
    test_seam::reset();
}

#[tokio::test]
async fn speech_missing_input_returns_400() {
    test_seam::reset();
    let req = post_json(
        "/audio/speech",
        serde_json::json!({
            "model": "tts-1",
            "voice": "alloy",
            // `input` missing
        }),
    );

    let resp = test_router().oneshot(req).await.unwrap();
    assert_eq!(resp.status(), StatusCode::BAD_REQUEST);
    assert_eq!(test_seam::call_count(), 0);
    test_seam::reset();
}

#[tokio::test]
async fn error_envelope_shape_matches_openai() {
    // Send any request that fails cleanly — the response envelope must
    // be exactly the shape OpenAI SDKs expect: an "error" object with
    // "message" (string), "type" (string), and either null or string
    // "param" and "code".
    test_seam::reset();
    let resp = test_router()
        .oneshot(post_json(
            "/chat/completions",
            serde_json::json!({ /* no fields */ }),
        ))
        .await
        .unwrap();
    // JSON deser fails at field level for missing `messages`, `model`
    let body = body_json(resp).await;
    let err = &body["error"];
    assert!(err.is_object(), "response must have an `error` object");
    assert!(err["message"].is_string());
    assert!(err["type"].is_string());
    // param/code may be null but the keys must exist per OpenAI shape
    assert!(err.get("param").is_some());
    assert!(err.get("code").is_some());
    test_seam::reset();
}

// ---------------------------------------------------------------------------
// Streaming chat completions: the round-1 finding #5 note is that the
// stream-forwarder task bills once at the end. Verify that request
// setup does NOT bill up front (stream=true takes a different code path
// than oneshot). Companion to the source-scan-replacement guarantees.
// ---------------------------------------------------------------------------

#[tokio::test]
async fn chat_completions_stream_does_not_bill_at_setup() {
    test_seam::reset();
    let req = Request::builder()
        .uri("/chat/completions")
        .method("POST")
        .header("content-type", "application/json")
        .header("authorization", format!("Bearer {TEST_ADMIN_TOKEN}"))
        .body(Body::from(
            serde_json::json!({
                "model": "gpt-4",
                "stream": true,
                "messages": [{ "role": "user", "content": "hi" }],
            })
            .to_string(),
        ))
        .unwrap();

    let _ = test_router().oneshot(req).await.unwrap();
    // The stream setup path calls check_compute_credits (no seam
    // record) and then attempts to open the stream — which fails at
    // AIService::global_instance(). NO bill_compute call happens here;
    // billing is deferred to end-of-stream. If setup starts calling
    // bill_compute up front, this fails.
    let calls = test_seam::calls();
    assert!(
        calls.is_empty(),
        "streaming chat setup should defer billing to end-of-stream; got calls: {calls:?}"
    );
    test_seam::reset();
}

// ---------------------------------------------------------------------------
// Streaming billing forwarder: the missing charge is the whole point of
// this section. On success the stream must bill exactly once (same shape
// as the non-stream path: ai_prompt, prompt+completion tokens, host-rate
// priced); on error it must not bill at all. The forwarder is exercised
// directly (no live LLM channel needed in unit tests).
// ---------------------------------------------------------------------------

use crate::ai_service::{AIService, PromptResult};

fn sample_prompt_result() -> PromptResult {
    PromptResult {
        text: "hello world".to_string(),
        prompt_tokens: 10,
        completion_tokens: 5,
        model_id: "gpt-4".to_string(),
        stop_reason: None,
    }
}

/// Restores multi-user mode + host rates on drop, so a panicking
/// assertion can't leak settings into the rest of the test binary (the
/// global in-memory DB is shared across all tests).
struct DbSettingsGuard {
    prev_multi_user: bool,
    prev_rates: Vec<(String, f64)>,
}

impl DbSettingsGuard {
    fn set(multi_user: bool, rates: &[(String, f64)]) -> Self {
        let prev_multi_user = crate::db::Ad4mDb::with_global_instance(|db| {
            db.get_multi_user_enabled().unwrap_or(false)
        });
        let prev_rates =
            crate::db::Ad4mDb::with_global_instance(|db| db.get_host_rates().unwrap_or_default());
        let _ = crate::db::Ad4mDb::with_global_instance(|db| {
            db.set_multi_user_enabled(multi_user)?;
            db.set_host_rates(rates)
        });
        Self {
            prev_multi_user,
            prev_rates,
        }
    }
}

impl Drop for DbSettingsGuard {
    fn drop(&mut self) {
        let _ = crate::db::Ad4mDb::with_global_instance(|db| {
            db.set_multi_user_enabled(self.prev_multi_user)?;
            db.set_host_rates(&self.prev_rates)
        });
    }
}

#[tokio::test]
async fn stream_completion_bills_once_on_success() {
    init_test_db();
    test_seam::reset();
    test_seam::force_result(test_seam::ForcedResult::Success);

    // bill_ai_operation needs a priced model; multi-user mode matches a
    // user session. The guard restores both even if an assertion below panics.
    let _guard = DbSettingsGuard::set(true, &[("gpt-4".to_string(), 0.5)]);

    // #1175: billing takes the user the request resolved. No token exists
    // here, so nothing can decode one to find the user.
    let (tx, rx) = tokio::sync::oneshot::channel();
    AIService::bill_and_forward_stream_result(
        Some("did:key:billing-user".to_string()),
        "gpt-4",
        Ok(sample_prompt_result()),
        tx,
    )
    .await;
    let forwarded = rx.await.unwrap().unwrap();
    assert_eq!(forwarded.text, "hello world");
    assert_eq!(forwarded.prompt_tokens, 10);
    assert_eq!(forwarded.completion_tokens, 5);

    let calls = test_seam::calls();
    assert_eq!(
        calls.len(),
        1,
        "stream completion must bill exactly once; got calls: {calls:?}"
    );
    assert_eq!(calls[0].agent_did, "did:key:billing-user");
    assert!(
        (calls[0].amount - 7.5).abs() < f64::EPSILON,
        "15 tokens @ 0.5"
    );
    assert_eq!(calls[0].operation, "ai_prompt");
    assert_eq!(
        calls[0].summary.as_deref(),
        Some("15 tokens (model: gpt-4)")
    );

    test_seam::reset();
}

#[tokio::test]
async fn stream_error_does_not_bill() {
    init_test_db();
    test_seam::reset();
    test_seam::force_result(test_seam::ForcedResult::Success);

    // Multi-user mode + a priced model are enabled on purpose: the only
    // thing that must stop billing here is the Err gate. Without this, the
    // skip would come from the missing user email and the test would pass
    // even if error streams did bill.
    let _guard = DbSettingsGuard::set(true, &[("gpt-4".to_string(), 0.5)]);

    // A user is passed on purpose: the skip must come from the Err gate,
    // not from a missing user (matches prompt_messages, which bills only
    // after a successful prompt).
    let result: Result<PromptResult, anyhow::Error> = Err(anyhow::anyhow!("inference failed"));
    let (tx, rx) = tokio::sync::oneshot::channel();
    AIService::bill_and_forward_stream_result(
        Some("billing-user@ex.test".to_string()),
        "gpt-4",
        result,
        tx,
    )
    .await;
    let err = rx.await.unwrap().unwrap_err();
    assert_eq!(err.to_string(), "inference failed");

    assert!(
        test_seam::calls().is_empty(),
        "failed streams must not bill; got calls: {:?}",
        test_seam::calls()
    );
    test_seam::reset();
}

#[tokio::test]
async fn stream_without_a_user_does_not_bill() {
    init_test_db();
    test_seam::reset();
    test_seam::force_result(test_seam::ForcedResult::Success);

    let (tx, rx) = tokio::sync::oneshot::channel();
    AIService::bill_and_forward_stream_result(None, "gpt-4", Ok(sample_prompt_result()), tx).await;
    let forwarded = rx.await.unwrap().unwrap();
    assert_eq!(forwarded.text, "hello world");

    assert!(
        test_seam::calls().is_empty(),
        "unauthenticated streams must not bill; got calls: {:?}",
        test_seam::calls()
    );
    test_seam::reset();
}

// ---------------------------------------------------------------------------
// flatten_message — tool results and tool calls folded into prompt text
// ---------------------------------------------------------------------------

fn tool_result(content: &str, tool_call_id: Option<&str>) -> ChatMessage {
    ChatMessage {
        role: Role::Tool,
        content: Some(ChatMessageContent::Text(content.to_string())),
        name: None,
        tool_calls: None,
        tool_call_id: tool_call_id.map(|s| s.to_string()),
    }
}

#[test]
fn tool_result_carries_its_call_id() {
    // Correlation matters the moment a turn dispatches more than one tool:
    // without the id the model sees an unordered pile of responses and has to
    // guess which answers which.
    let (role, text) = super::chat::flatten_message(&tool_result("42", Some("call_abc")));

    assert_eq!(role, "user");
    assert!(
        text.contains(r#"<tool_response id="call_abc">"#),
        "expected the id to survive, got: {text}"
    );
    assert!(text.contains("42"));
}

#[test]
fn tool_result_without_an_id_renders_the_bare_tag() {
    // Callers that send no id, and the hand-written messages in these tests,
    // must keep working rather than growing an empty attribute.
    let (_, text) = super::chat::flatten_message(&tool_result("42", None));

    assert!(text.contains("<tool_response>"), "got: {text}");
    assert!(!text.contains("id="), "got: {text}");
}

#[test]
fn tool_result_with_an_empty_id_renders_the_bare_tag() {
    let (_, text) = super::chat::flatten_message(&tool_result("42", Some("")));

    assert!(text.contains("<tool_response>"), "got: {text}");
    assert!(!text.contains("id="), "got: {text}");
}

// ---------------------------------------------------------------------------
// native_tools — /v1 chat for a provider that carries tools as data
// ---------------------------------------------------------------------------

use super::native_tools;
use crate::ai_service::providers::{ChatReply, ChatRole, ChatUsage};

fn messages(value: serde_json::Value) -> Vec<ChatMessage> {
    serde_json::from_value(value).expect("valid OpenAI messages")
}

fn reply_calling(text: &str) -> ChatReply {
    ChatReply {
        text: text.to_string(),
        tool_calls: vec![crate::ai_service::providers::ToolCall {
            id: "toolu_1".to_string(),
            name: "update_schema".to_string(),
            arguments: serde_json::json!({ "patches": [] }),
        }],
        usage: ChatUsage::default(),
        stop_reason: None,
    }
}

#[test]
fn parallel_tool_results_each_answer_their_own_call() {
    // A client that loads two things at once sends two `role:"tool"` messages
    // after one assistant turn. Both have to arrive as results, each naming its
    // call: a provider refuses the request if either call goes unanswered.
    let turns = native_tools::to_turns(&messages(serde_json::json!([
        { "role": "system", "content": "be terse" },
        { "role": "user", "content": "add a button" },
        {
            "role": "assistant", "content": null,
            "tool_calls": [
                { "id": "call_a", "type": "function", "function": { "name": "load_a", "arguments": "{}" } },
                { "id": "call_b", "type": "function", "function": { "name": "load_b", "arguments": "{}" } },
            ],
        },
        { "role": "tool", "tool_call_id": "call_a", "content": "section a" },
        { "role": "tool", "tool_call_id": "call_b", "content": "section b" },
    ])))
    .expect("maps");

    assert_eq!(turns.len(), 5);
    assert_eq!(turns[0].role, ChatRole::System);
    assert_eq!(turns[2].tool_calls.len(), 2);
    assert_eq!(turns[3].tool_result_for.as_deref(), Some("call_a"));
    assert_eq!(turns[3].content, "section a");
    assert_eq!(turns[4].tool_result_for.as_deref(), Some("call_b"));
    assert_eq!(turns[4].content, "section b");
}

#[test]
fn tool_call_arguments_reach_the_provider_as_an_object() {
    let turns = native_tools::to_turns(&messages(serde_json::json!([
        {
            "role": "assistant", "content": "",
            "tool_calls": [
                { "id": "call_a", "type": "function", "function": { "name": "update_schema", "arguments": "{\"patches\":[1]}" } },
            ],
        },
        { "role": "tool", "tool_call_id": "call_a", "content": "Patches applied." },
    ])))
    .expect("maps");

    assert_eq!(turns[0].tool_calls[0].arguments["patches"][0], 1);
}

#[test]
fn an_empty_placeholder_message_does_not_reach_the_provider() {
    // `content: null` with no tool_calls is legal on the OpenAI wire and
    // clients send it as a placeholder. The injected path read it as empty
    // prose; a provider refuses an empty message outright.
    let turns = native_tools::to_turns(&messages(serde_json::json!([
        { "role": "user", "content": "add a button" },
        { "role": "assistant", "content": null },
        { "role": "user", "content": "   " },
        { "role": "user", "content": "actually, two" },
    ])))
    .expect("maps");

    assert_eq!(turns.len(), 2);
    assert_eq!(turns[0].content, "add a button");
    assert_eq!(turns[1].content, "actually, two");
}

#[test]
fn a_blank_turn_that_carries_a_call_or_answers_one_is_kept() {
    // The drop is about turns with nothing on them. Removing one that holds a
    // `tool_use` — or the `tool_result` naming it — is the unbalanced
    // conversation the fold exists to prevent.
    let turns = native_tools::to_turns(&messages(serde_json::json!([
        { "role": "user", "content": "add a button" },
        {
            "role": "assistant", "content": null,
            "tool_calls": [
                { "id": "call_a", "type": "function", "function": { "name": "load_a", "arguments": "{}" } },
            ],
        },
        { "role": "tool", "tool_call_id": "call_a", "content": "" },
    ])))
    .expect("maps");

    assert_eq!(turns.len(), 3);
    assert_eq!(turns[1].tool_calls.len(), 1);
    assert_eq!(turns[2].tool_result_for.as_deref(), Some("call_a"));
}

#[test]
fn a_request_whose_messages_all_come_out_blank_is_a_bad_request() {
    // Sending nothing is refused by the provider, which would report as a 500
    // on a request the caller can see is empty.
    let err = native_tools::to_turns(&messages(serde_json::json!([
        { "role": "assistant", "content": null },
        { "role": "user", "content": "" },
    ])))
    .expect_err("refused");

    assert!(err.to_string().contains("content"));
}

#[test]
fn a_developer_message_is_a_system_turn() {
    // OpenAI's newer name for the system role; read as the user speaking it
    // would lose its authority.
    let turns = native_tools::to_turns(&messages(serde_json::json!([
        { "role": "developer", "content": "be terse" },
        { "role": "user", "content": "hi" },
    ])))
    .expect("maps");

    assert_eq!(turns[0].role, ChatRole::System);
}

#[test]
fn a_function_without_parameters_still_sends_an_object_schema() {
    let tools: Vec<ToolDef> = serde_json::from_value(serde_json::json!([
        { "type": "function", "function": { "name": "load_stores" } },
        { "type": "function", "function": {
            "name": "update_schema", "description": "Apply patches",
            "parameters": { "type": "object", "properties": { "patches": { "type": "array" } } },
        } },
    ]))
    .unwrap();

    let specs = native_tools::to_specs(&tools);

    assert_eq!(specs[0].name, "load_stores");
    assert_eq!(specs[0].description, "");
    assert_eq!(specs[0].parameters["type"], "object");
    assert_eq!(specs[1].description, "Apply patches");
    assert_eq!(
        specs[1].parameters["properties"]["patches"]["type"],
        "array"
    );
}

#[test]
fn parameters_that_are_not_a_schema_object_are_replaced() {
    // `"parameters": []` is the likeliest way a caller produces a request the
    // provider refuses: an `input_schema` has to be an object.
    let tools: Vec<ToolDef> = serde_json::from_value(serde_json::json!([
        { "type": "function", "function": { "name": "a", "parameters": [] } },
        { "type": "function", "function": { "name": "b", "parameters": "" } },
        { "type": "function", "function": { "name": "c", "parameters": null } },
    ]))
    .unwrap();

    for spec in native_tools::to_specs(&tools) {
        assert_eq!(spec.parameters["type"], "object", "{}", spec.name);
    }
}

#[test]
fn two_tools_of_one_name_are_named_as_a_bad_request() {
    // Anthropic refuses the pair, and choosing one of them for the caller is a
    // guess about which the model should be able to call.
    let tools: Vec<ToolDef> = serde_json::from_value(serde_json::json!([
        { "type": "function", "function": { "name": "load" } },
        { "type": "function", "function": { "name": "save" } },
        { "type": "function", "function": { "name": "load" } },
    ]))
    .unwrap();

    assert_eq!(native_tools::duplicate_tool_name(&tools), Some("load"));
    assert_eq!(native_tools::duplicate_tool_name(&tools[..2]), None);
}

#[test]
fn a_reply_with_calls_finishes_with_tool_calls_and_keeps_its_text() {
    let (message, finish_reason) = native_tools::response_message(reply_calling("Adding it now."));
    let body = serde_json::to_value(&message).unwrap();

    assert_eq!(finish_reason, "tool_calls");
    assert_eq!(body["content"], "Adding it now.");
    assert_eq!(body["tool_calls"][0]["id"], "toolu_1");
    assert_eq!(body["tool_calls"][0]["type"], "function");
    assert_eq!(body["tool_calls"][0]["function"]["name"], "update_schema");
    // A JSON string on the wire, as the OpenAI spec has it.
    assert_eq!(
        body["tool_calls"][0]["function"]["arguments"],
        r#"{"patches":[]}"#
    );
}

#[test]
fn a_reply_that_only_calls_omits_content() {
    let (message, _) = native_tools::response_message(reply_calling(""));
    let body = serde_json::to_value(&message).unwrap();

    assert!(body.get("content").is_none(), "{body}");
}

#[test]
fn arguments_a_provider_did_not_send_as_an_object_go_out_under_raw() {
    // `ContentBlock::input` is `#[serde(default)]`, so a `tool_use` block that
    // arrives without one reads as null. Sent on as `"null"`, a client parses
    // it and indexes the result — a failure in the caller, before the call can
    // be answered. Under `_raw` the call is still a call, and still wrong in a
    // way the model can see and correct.
    let reply = ChatReply {
        tool_calls: vec![crate::ai_service::providers::ToolCall {
            id: "toolu_1".to_string(),
            name: "update_schema".to_string(),
            arguments: serde_json::Value::Null,
        }],
        ..Default::default()
    };

    let (message, _) = native_tools::response_message(reply.clone());
    let body = serde_json::to_value(&message).unwrap();
    assert_eq!(
        body["tool_calls"][0]["function"]["arguments"],
        r#"{"_raw":"null"}"#
    );

    // The streamed framing of the same reply says the same thing.
    let chunks = native_tools::reply_chunks(&reply, "chatcmpl-1", "default", 7);
    let call = serde_json::to_value(&chunks[1]).unwrap();
    assert_eq!(
        call["choices"][0]["delta"]["tool_calls"][0]["function"]["arguments"],
        r#"{"_raw":"null"}"#
    );
}

#[test]
fn a_reply_without_calls_is_a_plain_stop() {
    let (message, finish_reason) = native_tools::response_message(ChatReply {
        text: "Done.".to_string(),
        ..Default::default()
    });
    let body = serde_json::to_value(&message).unwrap();

    assert_eq!(finish_reason, "stop");
    assert_eq!(body["content"], "Done.");
    assert!(body.get("tool_calls").is_none(), "{body}");
}

#[test]
fn a_streamed_reply_is_framed_as_role_text_calls_then_finish() {
    let chunks =
        native_tools::reply_chunks(&reply_calling("Adding it now."), "chatcmpl-1", "default", 7);
    let chunks: Vec<serde_json::Value> = chunks
        .iter()
        .map(|c| serde_json::to_value(c).unwrap())
        .collect();

    assert_eq!(chunks.len(), 4);
    assert_eq!(chunks[0]["choices"][0]["delta"]["role"], "assistant");
    assert_eq!(
        chunks[1]["choices"][0]["delta"]["content"],
        "Adding it now."
    );
    let call = &chunks[2]["choices"][0]["delta"]["tool_calls"][0];
    assert_eq!(call["index"], 0);
    assert_eq!(call["id"], "toolu_1");
    assert_eq!(call["function"]["name"], "update_schema");
    assert_eq!(call["function"]["arguments"], r#"{"patches":[]}"#);
    assert_eq!(chunks[3]["choices"][0]["finish_reason"], "tool_calls");
    for chunk in &chunks {
        assert_eq!(chunk["object"], "chat.completion.chunk");
        assert_eq!(chunk["id"], "chatcmpl-1");
    }
}

#[test]
fn a_streamed_reply_without_text_or_calls_is_role_then_stop() {
    let chunks = native_tools::reply_chunks(&ChatReply::default(), "chatcmpl-1", "default", 7);
    let last = serde_json::to_value(chunks.last().unwrap()).unwrap();

    assert_eq!(chunks.len(), 2);
    assert_eq!(last["choices"][0]["finish_reason"], "stop");
}

#[test]
fn usage_counts_cached_input_as_prompt_tokens() {
    // Anthropic reports cache reads and writes apart from input_tokens; an
    // OpenAI client reads prompt_tokens as everything that went in.
    let usage = native_tools::usage_of(&ChatUsage {
        input_tokens: Some(100),
        output_tokens: Some(20),
        cache_read_tokens: Some(7000),
        cache_write_tokens: Some(5),
    });

    assert_eq!(usage.prompt_tokens, 7105);
    assert_eq!(usage.completion_tokens, 20);
    assert_eq!(usage.total_tokens, 7125);
}

#[test]
fn usage_a_provider_did_not_report_reads_as_zero() {
    let usage = native_tools::usage_of(&ChatUsage::default());
    assert_eq!(usage.total_tokens, 0);
}

fn app_session() -> crate::agent::session::Session {
    use crate::agent::session::{Principal, Session};
    Session::for_test(Principal::Agent(crate::agent::AgentContext::main_agent()))
}

// A transcription delta used to go out without a check, so a revoked or expired token kept
// receiving transcripts until the client sent a message.
#[test]
fn a_transcription_delta_goes_out_only_while_the_token_holds() {
    use crate::agent::session::AuthError;
    let session = app_session();
    let frame = super::realtime::delta_frame(&session, "hello")
        .unwrap()
        .unwrap();
    assert!(frame.contains("hello"), "{frame}");
    assert_eq!(super::realtime::delta_frame(&session, "").unwrap(), None);

    session.grant().unwrap().ended.cancel();
    assert_eq!(
        super::realtime::delta_frame(&session, "hello"),
        Err(AuthError::Revoked)
    );
}

// The SSE chat stream used to run to its end after a revocation.
#[tokio::test]
async fn a_chat_stream_ends_when_its_session_is_revoked() {
    let session = app_session();
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel::<()>();
    let forwarder = super::chat::spawn_until_over(&session, async move {
        let _tx = tx;
        std::future::pending::<()>().await
    });
    session.grant().unwrap().ended.cancel();
    let ended = tokio::time::timeout(std::time::Duration::from_secs(2), rx.recv()).await;
    assert_eq!(ended, Ok(None), "the stream's sender is dropped");
    forwarder.await.unwrap();
}

#[tokio::test]
async fn a_hosted_executor_refuses_an_unpriced_model_before_it_computes() {
    init_test_db();
    let _guard = DbSettingsGuard::set(true, &[("other-model".to_string(), 0.5)]);
    let service = AIService::empty();
    let billed = Some("did:key:billing-user".to_string());

    // Hosted: the refusal is the price, not the missing model the compute would hit.
    let hosted = crate::test_utils::HostedConfig::set(true);
    let refused = service
        .prompt_messages("unpriced-model".into(), Vec::new(), billed.clone(), None)
        .await
        .unwrap_err();
    assert_eq!(
        refused.to_string(),
        "model unpriced-model has no price on this host"
    );
    // A caller nobody bills (the main agent) is not refused for the price.
    let unbilled = service
        .prompt_messages("unpriced-model".into(), Vec::new(), None, None)
        .await
        .unwrap_err();
    assert!(!unbilled.to_string().contains("has no price"), "{unbilled}");
    drop(hosted);

    // Self-hosted: the same call goes on to compute, and fails there.
    let _self_hosted = crate::test_utils::HostedConfig::set(false);
    let computed = service
        .prompt_messages("unpriced-model".into(), Vec::new(), billed, None)
        .await
        .unwrap_err();
    assert!(!computed.to_string().contains("has no price"), "{computed}");
}
