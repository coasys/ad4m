//! Transcription on an endpoint, and what streams and `/v1/audio/transcriptions` share:
//! billing and the `transcription-text` event.
//!
//! The client cuts utterances (WE's worklet, by energy); the executor scores each one with
//! Silero VAD ([`SpeechGate`], dev's gate and thresholds) and drops one that is not speech
//! (a cough, a keyboard, a fan) before any request: a model without VAD of its own makes
//! text up for it. Each utterance that passes is encoded as a 16 kHz mono PCM16 WAV and
//! sent as one `/v1/audio/transcriptions` call, one at a time, so text comes out in the
//! order the audio went in. An upstream that streams its transcript publishes each piece as
//! it decodes it, as dev published each Whisper segment
//! ([`RemoteTranscribe::transcribe_pieces`]); one that does not, the whole utterance.

use anyhow::anyhow;
use std::sync::Arc;
use tokio::sync::{broadcast, mpsc, oneshot};

use super::providers::audio::{
    require_transcription, AudioFile, OpenAiTranscribe, RemoteTranscribe, TranscribeFailure,
};
use super::Result;
use crate::events::{Audience, Event, Topic};
use crate::pubsub::get_global_pubsub;
use crate::types::{ModelType, TranscriptionTextFilter};

/// What every feed carries: 16 kHz mono `f32`.
pub(crate) const SAMPLE_RATE: u32 = 16_000;

/// The most audio one utterance may carry. The HTTP feed, realtime and service admission
/// share this ceiling.
pub(crate) const MAX_UTTERANCE_BYTES: usize = 10 * 1024 * 1024;
/// [`MAX_UTTERANCE_BYTES`] of `f32` samples.
pub(crate) const MAX_UTTERANCE_SAMPLES: usize = MAX_UTTERANCE_BYTES / std::mem::size_of::<f32>();
/// Utterances that may wait on one stream, not counting the one the worker is processing.
/// A ninth waiting utterance is refused. This is not a cap of eight in flight in total.
pub(super) const MAX_WAITING_UTTERANCES: usize = 8;

/// Silero's window at [`SAMPLE_RATE`]: 512 samples, 32 ms.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const VAD_WINDOW: usize = 512;
/// A window is speech above this probability (dev: the Kalosm rechunker's start threshold).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const VAD_SPEECH_PROBABILITY: f32 = 0.6;
/// An utterance is speech when at least this share of its windows is (dev: rejects
/// transients).
pub(crate) const VAD_MIN_SPEECH_RATIO: f32 = 0.33;

/// The server-side speech gate of a stream: Silero VAD over each fed utterance, its state
/// carried from one utterance to the next as dev's was. `None` when the model did not load:
/// on macOS, where ONNX Runtime is loaded at run time, until an explicit local AI install
/// put it in the store (`local::onnx_runtime`; a stream never downloads it). Every
/// utterance passes then, with a warning at open, rather than the stream refusing all audio.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) struct SpeechGate {
    vad: Option<voice_activity_detector::VoiceActivityDetector>,
}

/// wasm32: no VAD model and no ONNX Runtime — the gate is always open (`speech_ratio` 1.0),
/// the same state `SpeechGate` is in where ONNX Runtime is absent.
#[cfg(target_arch = "wasm32")]
pub(crate) struct SpeechGate;

#[cfg(target_arch = "wasm32")]
impl SpeechGate {
    pub(crate) fn new() -> Self {
        SpeechGate
    }

    pub(crate) fn speech_ratio(&mut self, _samples: &[f32]) -> f32 {
        1.0
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl SpeechGate {
    /// Without ONNX Runtime (macOS, before local AI is set up with transcription) the gate
    /// is open; nothing is downloaded.
    pub(crate) fn new() -> Self {
        if !super::local::onnx_runtime::ready() {
            log::warn!(
                "Silero VAD has no ONNX Runtime: this stream sends all audio. Set up local AI \
                 with transcription (ai.localInstall, ad4m-executor local-ai install) to get it"
            );
            return SpeechGate { vad: None };
        }
        // ort panics, rather than returning an error, on an ONNX Runtime it cannot load:
        // caught, so the stream still opens.
        let built = std::panic::catch_unwind(|| {
            voice_activity_detector::VoiceActivityDetector::builder()
                .sample_rate(SAMPLE_RATE as i64)
                .chunk_size(VAD_WINDOW)
                .build()
        });
        let vad = match built {
            Ok(Ok(vad)) => Some(vad),
            Ok(Err(e)) => {
                log::warn!("Silero VAD did not load ({e:?}): this stream sends all audio");
                None
            }
            Err(_) => {
                log::warn!("Silero VAD did not load (ONNX Runtime is missing): this stream sends all audio");
                None
            }
        };
        SpeechGate { vad }
    }

    /// The share of `samples`' whole windows that are speech; 0 for fewer than one window,
    /// 1 without a model.
    pub(crate) fn speech_ratio(&mut self, samples: &[f32]) -> f32 {
        let Some(vad) = self.vad.as_mut() else {
            return 1.0;
        };
        let mut total = 0usize;
        let mut speech = 0usize;
        for window in samples.chunks_exact(VAD_WINDOW) {
            total += 1;
            if vad.predict(window.iter().copied()) > VAD_SPEECH_PROBABILITY {
                speech += 1;
            }
        }
        if total == 0 {
            0.0
        } else {
            speech as f32 / total as f32
        }
    }

    /// Whether `samples` is speech, by dev's thresholds (the stream logs the ratio itself).
    #[cfg(test)]
    pub(crate) fn passes(&mut self, samples: &[f32]) -> bool {
        self.speech_ratio(samples) >= VAD_MIN_SPEECH_RATIO
    }
}

/// The client of the endpoint that serves transcription model `model_id`, the id the
/// endpoint knows the model by, and the endpoint's id.
pub(crate) fn endpoint_transcriber(model_id: &str) -> Result<(OpenAiTranscribe, String, String)> {
    let model = crate::db_backend::db_backend()
        .get_model(model_id.to_string())?
        .ok_or_else(|| anyhow!("No transcription model has the id '{model_id}'"))?;
    if model.model_type != ModelType::Transcription {
        return Err(anyhow!(
            "Model '{}' is not a transcription model",
            model.name
        ));
    }
    let endpoint = crate::db_backend::db_backend()
        .get_endpoint(&model.endpoint_id)?
        .ok_or_else(|| {
            anyhow!(
                "The endpoint of transcription model '{}' is gone",
                model.name
            )
        })?;
    require_transcription(&endpoint)?;
    Ok((
        OpenAiTranscribe::for_endpoint(&endpoint)?,
        model.remote_model,
        endpoint.id,
    ))
}

/// How long one upstream call of the transcription model `model_id` may take: its
/// endpoint's `request_timeout_secs`, else the provider's
/// [`REQUEST_TIMEOUT`](super::providers::audio::REQUEST_TIMEOUT).
/// The realtime `/v1` route reads it; the stream workers bound each call themselves.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn call_timeout(model_id: &str) -> std::time::Duration {
    let default = super::providers::audio::REQUEST_TIMEOUT;
    let db = crate::db_backend::db_backend();
    db.get_model(model_id.to_string())
        .ok()
        .flatten()
        .and_then(|model| db.get_endpoint(&model.endpoint_id).ok().flatten())
        .map_or(default, |endpoint| {
            super::endpoints::request_timeout(&endpoint, default)
        })
}

/// Bill `words` transcribed by `model_id` to the managed agent `agent_did` (`None`: the main
/// agent, which pays nothing). The one place transcription is billed: streams and
/// `/v1/audio/transcriptions` both come here, once per transcript.
pub(crate) fn bill_transcription(agent_did: Option<&str>, model_id: &str, words: usize) {
    if let Some(agent_did) = agent_did {
        // Insufficient credits: the text is already computed and is delivered; the next feed
        // is refused by the credit check.
        let _ = crate::billing::bill_ai_operation(
            agent_did,
            model_id,
            "ai_transcription",
            words,
            "words",
        );
    }
}

/// Send `text` of stream `stream_id` to the sessions of its owner `user_did`, and to the
/// stream's own listeners (`/v1/realtime`).
pub(crate) async fn publish_text(
    stream_id: &str,
    user_did: &str,
    text: &str,
    listeners: &broadcast::Sender<String>,
) {
    get_global_pubsub().await.publish_event(Event::new(
        Topic::AiTranscriptionText,
        Audience::agent(Some(user_did)),
        TranscriptionTextFilter {
            stream_id: stream_id.to_string(),
            text: text.to_string(),
            user_did: Some(user_did.to_string()),
        },
    ));
    let _ = listeners.send(text.to_string());
}

/// `samples` as a mono PCM16 WAV file at [`SAMPLE_RATE`]. Out-of-range samples clip.
pub(crate) fn wav_pcm16(samples: &[f32]) -> Vec<u8> {
    let data_len = (samples.len() * 2) as u32;
    let mut wav = Vec::with_capacity(44 + samples.len() * 2);
    wav.extend_from_slice(b"RIFF");
    wav.extend_from_slice(&(36 + data_len).to_le_bytes());
    wav.extend_from_slice(b"WAVEfmt ");
    wav.extend_from_slice(&16u32.to_le_bytes());
    wav.extend_from_slice(&1u16.to_le_bytes()); // PCM
    wav.extend_from_slice(&1u16.to_le_bytes()); // mono
    wav.extend_from_slice(&SAMPLE_RATE.to_le_bytes());
    wav.extend_from_slice(&(SAMPLE_RATE * 2).to_le_bytes()); // bytes per second
    wav.extend_from_slice(&2u16.to_le_bytes()); // block align
    wav.extend_from_slice(&16u16.to_le_bytes()); // bits per sample
    wav.extend_from_slice(b"data");
    wav.extend_from_slice(&data_len.to_le_bytes());
    for sample in samples {
        let pcm = (sample.clamp(-1.0, 1.0) * i16::MAX as f32).round() as i16;
        wav.extend_from_slice(&pcm.to_le_bytes());
    }
    wav
}

/// What the worker did with one accepted utterance.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum UtteranceOutcome {
    Transcribed,
    Silence,
    Empty,
    UpstreamFailed,
    InsufficientCredits,
    GateFailed,
}

impl UtteranceOutcome {
    fn label(self) -> &'static str {
        match self {
            Self::Transcribed => "transcribed",
            Self::Silence => "silence",
            Self::Empty => "empty",
            Self::UpstreamFailed => "upstream_failed",
            Self::InsufficientCredits => "insufficient_credits",
            Self::GateFailed => "gate_failed",
        }
    }

    /// The level of an utterance's completion line. Silence and empty audio never reach the
    /// speech server and come several times a minute per open stream: debug. The rest
    /// reached it, or failed: info.
    fn log_level(self) -> log::Level {
        match self {
            Self::Silence | Self::Empty => log::Level::Debug,
            Self::Transcribed
            | Self::UpstreamFailed
            | Self::InsufficientCredits
            | Self::GateFailed => log::Level::Info,
        }
    }
}

/// Timing from server admission. The log's `latency_ms` is [`Self::upstream_ms`] when a
/// call was made. It is not the wait in the queue, and it does not include the browser.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct UtteranceCompletion {
    pub queue_wait_ms: u128,
    pub total_ms: u128,
    /// The upstream call only. `None` when the worker made no call.
    pub upstream_ms: Option<u128>,
    pub outcome: UtteranceOutcome,
    /// Utterances still queued after this one was taken.
    pub waiting_depth: usize,
}

/// One fed utterance, and where its outcome goes.
pub(super) struct Utterance {
    pub samples: Vec<f32>,
    pub done: oneshot::Sender<Result<()>>,
    /// When admission accepted it. Queue wait starts here.
    pub enqueued_at: crate::rt::time::TimerInstant,
}

/// A stream on an endpoint. Its worker takes the utterances in the order they were fed.
pub(super) struct RemoteStream {
    pub stream_id: String,
    /// The executor's model id: the billing key.
    pub model_id: String,
    /// The id the upstream knows.
    pub remote_model: String,
    /// The endpoint `client` calls.
    pub endpoint_id: String,
    pub client: Arc<dyn RemoteTranscribe>,
    pub agent_did: Option<String>,
    pub user_did: String,
    pub listeners: broadcast::Sender<String>,
    /// `None` once the gate failed.
    pub gate: Option<SpeechGate>,
    /// The completion record the worker logs. Production passes `None`.
    pub completions: Option<mpsc::UnboundedSender<UtteranceCompletion>>,
}

struct Finished {
    result: Result<()>,
    upstream_ms: Option<u128>,
    outcome: UtteranceOutcome,
    audio_ms: u64,
    words: usize,
    streamed: bool,
}

impl Finished {
    fn early(result: Result<()>, outcome: UtteranceOutcome, audio_ms: u64) -> Self {
        Self {
            result,
            upstream_ms: None,
            outcome,
            audio_ms,
            words: 0,
            streamed: false,
        }
    }
}

impl RemoteStream {
    /// Transcribe each utterance in turn until the stream closes (its sender is dropped);
    /// the ones already fed are still answered.
    pub(super) async fn run(mut self, mut utterances: mpsc::Receiver<Utterance>) {
        while let Some(utterance) = utterances.recv().await {
            let queue_wait_ms = utterance.enqueued_at.elapsed().as_millis();
            // Still waiting after this utterance was taken. The channel is the counter.
            let waiting_depth = utterances.len();
            let finished = self.transcribe(utterance.samples).await;
            let total_ms = utterance.enqueued_at.elapsed().as_millis();
            let completion = UtteranceCompletion {
                queue_wait_ms,
                total_ms,
                upstream_ms: finished.upstream_ms,
                outcome: finished.outcome,
                waiting_depth,
            };
            self.log_completion(&finished, &completion);
            if let Some(tx) = &self.completions {
                let _ = tx.send(completion);
            }
            let _ = utterance.done.send(finished.result);
        }
        log::info!("Transcription stream {} closed", self.stream_id);
    }

    /// `latency_ms` is the upstream call. It is omitted when there was no call.
    fn log_completion(&self, done: &Finished, completion: &UtteranceCompletion) {
        let outcome = completion.outcome.label();
        if let Some(latency_ms) = completion.upstream_ms {
            log::info!(
                "transcription stream={} model={} audio_ms={} queue_wait_ms={} total_ms={} latency_ms={latency_ms} outcome={outcome} words={} streamed={} waiting_depth={}",
                self.stream_id,
                self.remote_model,
                done.audio_ms,
                completion.queue_wait_ms,
                completion.total_ms,
                done.words,
                done.streamed,
                completion.waiting_depth,
            );
        } else {
            log::log!(
                completion.outcome.log_level(),
                "transcription stream={} model={} audio_ms={} queue_wait_ms={} total_ms={} outcome={outcome} waiting_depth={}",
                self.stream_id,
                self.remote_model,
                done.audio_ms,
                completion.queue_wait_ms,
                completion.total_ms,
                completion.waiting_depth,
            );
        }
    }

    /// One upstream call, for an utterance the gate takes as speech. Each piece of text a
    /// streaming upstream decodes is published as it arrives; the words are billed once,
    /// from the whole transcript. A failure is logged, acted on for the endpoint
    /// (`endpoints::after_failed_request`) and returned to the feed; nothing more is
    /// published, and only what was published is billed.
    async fn transcribe(&mut self, samples: Vec<f32>) -> Finished {
        let audio_ms = samples.len() as u64 * 1000 / SAMPLE_RATE as u64;
        if samples.is_empty() {
            return Finished::early(Ok(()), UtteranceOutcome::Empty, audio_ms);
        }
        // Silero takes milliseconds per second of audio: on a blocking thread, not on a
        // worker of the runtime. The gate goes along and comes back with its state; when it
        // panicked it does not come back, and the stream sends no more audio.
        let Some(gate) = self.gate.take() else {
            return Finished::early(
                Err(anyhow!(
                    "The speech gate of this stream failed: it transcribes no more audio"
                )),
                UtteranceOutcome::GateFailed,
                audio_ms,
            );
        };
        let (gate, samples, speech_ratio) = match crate::rt::spawn_blocking(move || {
            let mut gate = gate;
            let ratio = gate.speech_ratio(&samples);
            (gate, samples, ratio)
        })
        .await
        {
            Ok(parts) => parts,
            Err(e) => {
                return Finished::early(
                    Err(anyhow!("The speech gate failed: {e}")),
                    UtteranceOutcome::GateFailed,
                    audio_ms,
                );
            }
        };
        self.gate = Some(gate);
        if speech_ratio < VAD_MIN_SPEECH_RATIO {
            log::debug!(
                "transcription stream={} audio_ms={audio_ms} dropped by the speech gate (speech_ratio={speech_ratio:.2})",
                self.stream_id
            );
            return Finished::early(Ok(()), UtteranceOutcome::Silence, audio_ms);
        }
        // Checked again here, not only when the utterance was fed: utterances queue, and the
        // bill of one lands before the next is sent.
        if let Some(agent_did) = self.agent_did.as_deref() {
            if crate::billing::check_compute_credits(agent_did).is_err() {
                return Finished::early(
                    Err(anyhow!("Insufficient compute credits")),
                    UtteranceOutcome::InsufficientCredits,
                    audio_ms,
                );
            }
        }
        let audio = AudioFile {
            bytes: wav_pcm16(&samples),
            file_name: "utterance.wav".into(),
            mime: "audio/wav".into(),
        };
        let started = crate::rt::time::TimerInstant::now();
        let (pieces_tx, mut pieces) = mpsc::unbounded_channel::<String>();
        let call = self
            .client
            .transcribe_pieces(&self.remote_model, audio, &pieces_tx);
        tokio::pin!(call);
        let mut published = String::new();
        let outcome = loop {
            tokio::select! {
                biased;
                Some(piece) = pieces.recv() => self.publish_piece(&piece, &mut published).await,
                outcome = &mut call => break outcome,
            }
        };
        // Only the upstream call: the drain, failure handling and billing below are not timed.
        let upstream_ms = started.elapsed().as_millis();
        while let Ok(piece) = pieces.try_recv() {
            self.publish_piece(&piece, &mut published).await;
        }
        let text = match outcome {
            Ok(text) => text,
            Err(e) => {
                log::warn!(
                    "transcription stream={} model={} audio_ms={audio_ms} failed: {e:#}",
                    self.stream_id,
                    self.remote_model
                );
                super::endpoints::after_failed_request(&self.endpoint_id, &self.remote_model, &e);
                let words = published.split_whitespace().count();
                if words > 0 {
                    bill_transcription(self.agent_did.as_deref(), &self.model_id, words);
                }
                return Finished {
                    result: Err(anyhow!(TranscribeFailure::of(&e).to_string())),
                    upstream_ms: Some(upstream_ms),
                    outcome: UtteranceOutcome::UpstreamFailed,
                    audio_ms,
                    words,
                    streamed: !published.is_empty(),
                };
            }
        };
        let words = text.split_whitespace().count();
        if words > 0 {
            bill_transcription(self.agent_did.as_deref(), &self.model_id, words);
        }
        if words > 0 && published.is_empty() {
            publish_text(&self.stream_id, &self.user_did, &text, &self.listeners).await;
        }
        Finished {
            result: Ok(()),
            upstream_ms: Some(upstream_ms),
            outcome: UtteranceOutcome::Transcribed,
            audio_ms,
            words,
            streamed: !published.is_empty(),
        }
    }

    /// Publish one streamed piece as the upstream sent it, its spacing kept: a piece that is
    /// only a space separates the words on each side of it. Empty ones are skipped.
    async fn publish_piece(&self, piece: &str, published: &mut String) {
        if piece.is_empty() {
            return;
        }
        published.push_str(piece);
        publish_text(&self.stream_id, &self.user_did, piece, &self.listeners).await;
    }
}

/// "If you can read this, transcription is working": `tests/transcription_test.wav`, 16 kHz
/// mono PCM16, 4.9 s, as samples.
#[cfg(test)]
pub(crate) fn speech_fixture() -> Vec<f32> {
    let wav = std::fs::read(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../tests/transcription_test.wav"
    ))
    .expect("the test recording is in the repo");
    assert_eq!(&wav[36..40], b"data", "a plain 44-byte header");
    wav[44..]
        .chunks_exact(2)
        .map(|c| i16::from_le_bytes([c[0], c[1]]) as f32 / i16::MAX as f32)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Utterances that never reached the speech server log at debug; the rest at info.
    #[test]
    fn only_utterances_that_reached_the_server_or_failed_log_at_info() {
        use log::Level;
        use UtteranceOutcome::*;
        assert_eq!(Silence.log_level(), Level::Debug);
        assert_eq!(Empty.log_level(), Level::Debug);
        for outcome in [Transcribed, UpstreamFailed, InsufficientCredits, GateFailed] {
            assert_eq!(outcome.log_level(), Level::Info, "{outcome:?}");
        }
    }

    /// The samples of a 16 kHz mono PCM16 WAV, whatever chunks precede `data`.
    fn wav_samples(path: &str) -> Vec<f32> {
        let wav = std::fs::read(path).unwrap();
        assert_eq!(u32::from_le_bytes(wav[24..28].try_into().unwrap()), 16_000);
        let mut at = 12;
        loop {
            let size = u32::from_le_bytes(wav[at + 4..at + 8].try_into().unwrap()) as usize;
            if &wav[at..at + 4] == b"data" {
                return wav[at + 8..at + 8 + size]
                    .chunks_exact(2)
                    .map(|c| i16::from_le_bytes([c[0], c[1]]) as f32 / i16::MAX as f32)
                    .collect();
            }
            at += 8 + size + size % 2;
        }
    }

    // The gate's model loads from the weights compiled in, and scores the recordings as
    // speech and silence as not. On macOS, with no ONNX Runtime in the store yet, the gate
    // is open and downloads nothing; the test fetches it as an explicit install does, and
    // the next gate has the model.
    #[test]
    fn the_speech_gate_takes_speech_and_drops_silence_and_short_clicks() {
        let mut gate = SpeechGate::new();
        if gate.vad.is_none() {
            assert!(
                cfg!(target_os = "macos"),
                "linked in: the model loads at once"
            );
            let store = super::super::local::install::Store::new(
                super::super::local::store_root(None).unwrap(),
            );
            tokio::runtime::Runtime::new()
                .unwrap()
                .block_on(async {
                    let client = super::super::local::install::http_client()?;
                    super::super::local::onnx_runtime::fetch_pinned(
                        &store,
                        &client,
                        super::super::local::onnx_runtime::pinned(),
                        &|_| {},
                    )
                    .await
                })
                .unwrap();
            gate = SpeechGate::new();
        }
        assert!(gate.vad.is_some(), "the model loaded");
        let speech = speech_fixture();
        let ratio = gate.speech_ratio(&speech);
        assert!(ratio >= VAD_MIN_SPEECH_RATIO, "speech scored {ratio}");
        assert!(gate.passes(&speech));
        for name in ["meeting-am-michael", "weather-bf-emma"] {
            let samples = wav_samples(&format!(
                "{}/../ai-wind-tunnel/fixtures/audio/{name}.wav",
                env!("CARGO_MANIFEST_DIR")
            ));
            let ratio = gate.speech_ratio(&samples);
            assert!(ratio >= VAD_MIN_SPEECH_RATIO, "{name} scored {ratio}");
        }
        assert!(!gate.passes(&vec![0.0; 16_000]));
        assert_eq!(
            gate.speech_ratio(&[0.5; VAD_WINDOW - 1]),
            0.0,
            "under one window"
        );
    }

    /// An upstream that must not be called.
    struct NoUpstream;

    #[cfg_attr(not(target_arch = "wasm32"), async_trait::async_trait)]
    #[cfg_attr(target_arch = "wasm32", async_trait::async_trait(?Send))]
    impl RemoteTranscribe for NoUpstream {
        async fn transcribe(
            &self,
            _model: &str,
            _audio: AudioFile,
            _fields: Vec<(String, String)>,
        ) -> anyhow::Result<super::super::providers::audio::TranscribeReply> {
            panic!("the upstream was called");
        }
    }

    // A gate that panicked left the stream with no gate, and every later utterance, silence
    // too, went to the upstream.
    #[tokio::test]
    async fn a_stream_whose_gate_failed_sends_nothing_more() {
        let (listeners, _) = broadcast::channel(4);
        let mut stream = RemoteStream {
            stream_id: "s".into(),
            model_id: "m".into(),
            remote_model: "r".into(),
            endpoint_id: "e".into(),
            client: Arc::new(NoUpstream),
            agent_did: None,
            user_did: "did:key:owner".into(),
            listeners,
            gate: None,
            completions: None,
        };
        assert!(stream.transcribe(vec![0.0; 16_000]).await.result.is_err());
    }

    #[test]
    fn a_wav_is_16_khz_mono_pcm16_and_clips() {
        let wav = wav_pcm16(&[0.0, 1.0, -1.0, 2.0, 0.5]);
        assert_eq!(&wav[0..4], b"RIFF");
        assert_eq!(&wav[8..16], b"WAVEfmt ");
        assert_eq!(u32::from_le_bytes(wav[4..8].try_into().unwrap()), 36 + 10);
        assert_eq!(u16::from_le_bytes([wav[22], wav[23]]), 1, "mono");
        assert_eq!(u32::from_le_bytes(wav[24..28].try_into().unwrap()), 16_000);
        assert_eq!(u16::from_le_bytes([wav[34], wav[35]]), 16, "bits");
        assert_eq!(&wav[36..40], b"data");
        assert_eq!(u32::from_le_bytes(wav[40..44].try_into().unwrap()), 10);
        let pcm: Vec<i16> = wav[44..]
            .chunks_exact(2)
            .map(|c| i16::from_le_bytes([c[0], c[1]]))
            .collect();
        assert_eq!(pcm, vec![0, i16::MAX, -i16::MAX, i16::MAX, 16384]);
    }

    // The guard of round-1 finding #2 (double billing), now that two paths transcribe: the
    // operation label appears once in the transcription code, here.
    #[test]
    fn transcription_is_billed_in_one_place() {
        let label = concat!("\"ai_", "transcription\"");
        let sources = [
            ("ai_service/mod.rs", include_str!("mod.rs")),
            (
                "ai_service/transcription.rs",
                include_str!("transcription.rs"),
            ),
            ("api/ai_ws.rs", include_str!("../api/ai_ws.rs")),
            (
                "api/openai_compat/audio.rs",
                include_str!("../api/openai_compat/audio.rs"),
            ),
            (
                "api/openai_compat/realtime.rs",
                include_str!("../api/openai_compat/realtime.rs"),
            ),
        ];
        let places: Vec<&str> = sources
            .iter()
            .filter(|(_, source)| source.contains(label))
            .map(|(file, _)| *file)
            .collect();
        assert_eq!(places, vec!["ai_service/transcription.rs"]);
        assert_eq!(include_str!("transcription.rs").matches(label).count(), 1);
    }
}
