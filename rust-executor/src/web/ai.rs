//! AI in the web executor: what reaches `crate::ai_service` without the HTTP server.
//!
//! `ai.transcriptionFeed`: the binary utterance feed the SDK's
//! `AIClient.feedTranscriptionStream` makes (on native it is the axum handler
//! `POST /api/v1/ai/transcription/feed`). The page's `fetchImpl` routes that URL here
//! instead of to a socket: the body is binary audio that WS JSON frames cannot carry.
//! `api::ai_ws::feed_utterance` runs the same checks the handler does.

/// One utterance of PCM Float32 little-endian samples (`body`) for each of `stream_ids`,
/// as the operator. The checks are `feed_utterance`'s: capability, credits, the stream
/// count and size ceilings, the Float32 alignment, then the per-stream results — the
/// first failure is the error, as the feed's is.
pub async fn transcription_feed(stream_ids: Vec<String>, body: &[u8]) -> Result<(), String> {
    let Some(operator) = crate::web::boot::operator() else {
        return Err("the web executor is not booted".to_string());
    };
    crate::api::ai_ws::feed_utterance(&operator, stream_ids, body)
        .await
        .map_err(|e| e.to_string())
}
