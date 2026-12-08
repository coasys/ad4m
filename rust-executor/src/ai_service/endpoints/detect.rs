//! Which model servers run on this machine (`ai.detectEndpoints`, plan §3.2).
//!
//! Probes the usual ports on the loopback names of [`HOSTS`] and classifies each answer
//! by its shape, never by the port alone: 8000 and 8080 are popular with unrelated
//! services. The scan reports what every probe saw ([`EndpointProbe`]): an empty
//! `endpoints` is then a list of refused ports to the operator, not silence. Nothing is
//! saved; the operator decides what to register.

use serde_json::Value;
use std::time::Duration;
use url::Url;

use crate::ai_service::providers::discovery::{
    discover_for, endpoint_capabilities, guess_capabilities,
};
use crate::ai_service::providers::http::credentialed_http;
use crate::types::{
    AiCapability, DetectedEndpoint, EndpointKind, EndpointProbe, EndpointProbeState, EndpointScan,
};

/// Per request. A local server answers in milliseconds; a closed port refuses at once.
const PROBE_TIMEOUT: Duration = Duration::from_millis(500);

/// Ollama; llama-server (default, and the Docker examples' 8080, which whisper.cpp also
/// uses); vLLM and speaches; the Parakeet server; LM Studio.
const PORTS: [u16; 6] = [11434, 9931, 8080, 8000, 5092, 1234];

/// The loopback names detection probes. IPv4 first: a server on both answers once, as
/// its IPv4 address. `[::1]` covers a server bound to IPv6 alone.
#[cfg(not(target_arch = "wasm32"))]
pub const HOSTS: [&str; 2] = ["127.0.0.1", "[::1]"];

/// The loopback names detection probes. IPv4 first: a server on both answers once, as
/// its IPv4 address. `localhost`, never `[::1]`: the browser resolves localhost to ::1
/// itself, so an IPv6-only server is still found — and the page's CSP that allows
/// loopback names `localhost` and `127.0.0.1`, where every probe to the literal `[::1]`
/// is refused by the CSP before it is sent.
#[cfg(target_arch = "wasm32")]
pub const HOSTS: [&str; 2] = ["127.0.0.1", "localhost"];

/// The model servers on this machine's loopback ports, without the ports this executor's
/// local AI runs on: those are registered already, as managed endpoints.
pub async fn detect_endpoints() -> EndpointScan {
    let managed = managed_ports();
    let candidates = HOSTS
        .iter()
        .flat_map(|host| {
            PORTS.iter().map(move |port| {
                Url::parse(&format!("http://{host}:{port}")).expect("a loopback URL parses")
            })
        })
        .filter(|url| !url.port().is_some_and(|port| managed.contains(&port)))
        .collect();
    detect_on(candidates).await
}

/// The ports detection probes, for the local AI supervisor to stay off.
pub const PROBED_PORTS: [u16; 6] = PORTS;

/// The loopback ports of the managed endpoints (`Endpoint::managed`).
fn managed_ports() -> Vec<u16> {
    crate::db_backend::db_backend()
        .get_endpoints()
        .unwrap_or_default()
        .iter()
        .filter(|endpoint| endpoint.managed)
        .filter_map(|endpoint| endpoint.base_url.port())
        .collect()
}

/// The model servers among `candidates`, one per port and kind, in candidate order,
/// and what each probe saw at the transport level.
pub async fn detect_on(candidates: Vec<Url>) -> EndpointScan {
    let probed = futures::future::join_all(candidates.into_iter().map(probe)).await;
    let mut seen = Vec::new();
    let mut endpoints = Vec::new();
    let mut probes = Vec::new();
    for (endpoint, report) in probed {
        if let Some(endpoint) = endpoint {
            let key = (endpoint.base_url.port(), endpoint.kind);
            if !seen.contains(&key) {
                seen.push(key);
                endpoints.push(endpoint);
            }
        }
        probes.push(report);
    }
    EndpointScan { endpoints, probes }
}

/// One probe of `base_url`: the model server it answers as, and the probe's own report.
async fn probe(base_url: Url) -> (Option<DetectedEndpoint>, EndpointProbe) {
    let (endpoint, reaches) = classify(base_url.clone()).await;
    let state = if endpoint.is_some() {
        EndpointProbeState::Answered
    } else {
        probe_state(&base_url, &reaches).await
    };
    (endpoint, EndpointProbe { base_url, state })
}

/// The state `reaches` add up to. An HTTP answer — even an error status or a body that
/// is not JSON — means the port speaks HTTP but is no model server. On wasm32 a failed
/// fetch is a `TypeError` whatever the cause, so a `no-cors` probe decides: an opaque
/// answer is a listening server the site may not read ([`EndpointProbeState::Blocked`]);
/// a rejection is a dead port.
#[allow(unused_variables)] // `base_url` is probed again on wasm32 only.
async fn probe_state(base_url: &Url, reaches: &[Reach]) -> EndpointProbeState {
    if reaches.iter().any(|reach| matches!(reach, Reach::Http)) {
        return EndpointProbeState::Answered;
    }
    #[cfg(target_arch = "wasm32")]
    if reaches.iter().any(|reach| matches!(reach, Reach::Failed)) {
        return match opaque_probe(base_url).await {
            Listen::Opaque => EndpointProbeState::Blocked,
            Listen::Rejected => EndpointProbeState::Refused,
            Listen::Silent => EndpointProbeState::Silent,
        };
    }
    if reaches.iter().any(|reach| matches!(reach, Reach::Silent)) {
        return EndpointProbeState::Silent;
    }
    EndpointProbeState::Refused
}

/// What one probe fetch saw at the transport level: the report's raw material.
enum Reach {
    /// An HTTP response came back (any status; the body may still fail to parse).
    Http,
    /// The connection was refused: nothing listens on the port. Native only — a wasm32
    /// fetch cannot tell a refusal from a CORS-blocked port ([`Reach::Failed`]).
    #[cfg(not(target_arch = "wasm32"))]
    Refused,
    /// No usable answer inside the probe timeout: a port that accepts and hangs, a
    /// timeout, a reset mid-request.
    Silent,
    /// wasm32: the fetch rejected with no response — a CORS refusal, a CSP refusal
    /// and a dead port look the same to `fetch`; `opaque_probe` tells them apart.
    #[cfg(target_arch = "wasm32")]
    Failed,
}

/// The transport outcome of a failed `send`, by target.
///
/// Native: `is_connect` is the refused connection — nothing listens. Anything else
/// (the client's own timeout, a reset mid-request) is a port that took the connection
/// but gave no usable answer.
#[cfg(not(target_arch = "wasm32"))]
fn reach_of(error: &reqwest::Error) -> Reach {
    if error.is_connect() {
        Reach::Refused
    } else {
        Reach::Silent
    }
}

/// wasm32's fetch reports every failure alike, so the probe is only `Failed` until
/// [`opaque_probe`] splits a listening-but-CORS-refused server from a dead port.
#[cfg(target_arch = "wasm32")]
fn reach_of(_error: &reqwest::Error) -> Reach {
    Reach::Failed
}

/// What a `no-cors` probe can learn that the reading fetch could not.
#[cfg(target_arch = "wasm32")]
enum Listen {
    /// An opaque response: a server listens, and this site may not read it.
    Opaque,
    /// The no-cors fetch rejected too: nothing listens on the port.
    Rejected,
    /// No answer inside the probe timeout.
    Silent,
}

/// `fetch(base_url, { mode: "no-cors" })` through `js_sys` — reqwest's fetch backend
/// sets no mode. It resolves to an opaque response only when a server answers, which
/// splits a CORS refusal (listening, unreadable) from a dead port (rejects the same
/// way the reading fetch did).
#[cfg(target_arch = "wasm32")]
async fn opaque_probe(base_url: &Url) -> Listen {
    use wasm_bindgen::JsCast;
    let global = js_sys::global();
    let init = js_sys::Object::new();
    let _ = js_sys::Reflect::set(&init, &"mode".into(), &"no-cors".into());
    let _ = js_sys::Reflect::set(&init, &"cache".into(), &"no-store".into());
    let sent = js_sys::Reflect::get(&global, &"fetch".into())
        .ok()
        .and_then(|fetch| fetch.dyn_into::<js_sys::Function>().ok())
        .and_then(|fetch| {
            fetch
                .call2(&global, &base_url.as_str().into(), &init)
                .ok()
                .and_then(|value| value.dyn_into::<js_sys::Promise>().ok())
        });
    let Some(promise) = sent else {
        return Listen::Rejected;
    };
    match crate::rt::time::timeout(PROBE_TIMEOUT, wasm_bindgen_futures::JsFuture::from(promise))
        .await
    {
        Ok(Ok(_)) => Listen::Opaque,
        Ok(Err(_)) => Listen::Rejected,
        Err(_) => Listen::Silent,
    }
}

async fn get_json(http: &reqwest::Client, url: String) -> (Option<Value>, Reach) {
    // wasm32's fetch backend has no request timeout, and resolves the send at the headers:
    // one deadline covers the send and the body, or a port that sends headers and stalls
    // would hold the scan.
    let probe = async {
        let response = match http.get(url).send().await {
            Ok(response) => response,
            Err(error) => return (None, reach_of(&error)),
        };
        if !response.status().is_success() {
            return (None, Reach::Http);
        }
        match super::super::providers::http::read_json(response).await {
            Ok(value) => (Some(value), Reach::Http),
            Err(_) => (None, Reach::Http),
        }
    };
    match crate::rt::time::timeout(PROBE_TIMEOUT, probe).await {
        Ok(answer) => answer,
        Err(_) => (None, Reach::Silent),
    }
}

/// What answers at `base_url`, by the shape of its answers: Ollama's `/api/version`,
/// llama-server's `/props`, else an OpenAI-shaped `/v1/models` (vLLM marks its models
/// `owned_by: "vllm"`; a server that lists only speech models is an audio server). The
/// Vec is what each probe fetch saw at the transport level, for the scan's report.
async fn classify(base_url: Url) -> (Option<DetectedEndpoint>, Vec<Reach>) {
    let mut reaches = Vec::new();
    let Some(http) = credentialed_http(PROBE_TIMEOUT).build().ok() else {
        return (None, reaches);
    };
    let root = base_url.as_str().trim_end_matches('/').to_string();

    let (version, reach) = get_json(&http, format!("{root}/api/version")).await;
    reaches.push(reach);
    let kind = if version.is_some_and(|v| v.get("version").is_some()) {
        EndpointKind::Ollama
    } else {
        let (props, reach) = get_json(&http, format!("{root}/props")).await;
        reaches.push(reach);
        if props.is_some_and(|v| v.is_object()) {
            EndpointKind::LlamaServer
        } else {
            let (listing, reach) = get_json(&http, format!("{root}/v1/models")).await;
            reaches.push(reach);
            let Some(entries) = listing
                .as_ref()
                .and_then(|listing| listing.get("data"))
                .and_then(Value::as_array)
            else {
                return (None, reaches);
            };
            let owned_by_vllm = entries
                .iter()
                .any(|e| e.get("owned_by").and_then(Value::as_str) == Some("vllm"));
            let speech_only = !entries.is_empty()
                && entries.iter().all(|e| {
                    e.get("id").and_then(Value::as_str).is_some_and(|id| {
                        guess_capabilities(EndpointKind::OpenAiCompatible, id)
                            .iter()
                            .all(|c| {
                                matches!(c, AiCapability::Transcription | AiCapability::Speech)
                            })
                    })
                });
            if owned_by_vllm {
                EndpointKind::Vllm
            } else if speech_only {
                EndpointKind::OpenAiAudio
            } else {
                EndpointKind::OpenAiCompatible
            }
        }
    };

    let models = discover_for(kind, base_url.clone(), "", PROBE_TIMEOUT)
        .list_models()
        .await
        .unwrap_or_default();
    (
        Some(DetectedEndpoint {
            kind,
            capabilities: endpoint_capabilities(kind, &models),
            served_models: models.into_iter().map(|model| model.id).collect(),
            base_url,
        }),
        reaches,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    async fn serving(routes: &[(&str, &str, Value)]) -> mockito::ServerGuard {
        let mut server = mockito::Server::new_async().await;
        for (method, path, body) in routes {
            server
                .mock(method, *path)
                .with_status(200)
                .with_body(body.to_string())
                .create_async()
                .await;
        }
        server
    }

    async fn kind_of(server: &mockito::ServerGuard) -> Option<EndpointKind> {
        classify(Url::parse(&server.url()).unwrap())
            .await
            .0
            .map(|endpoint| endpoint.kind)
    }

    /// A port that accepts every connection and never answers one.
    async fn hung_port() -> Url {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0")
            .await
            .expect("binds");
        let port = listener.local_addr().expect("has an address").port();
        let _held = crate::rt::spawn(async move {
            while let Ok((socket, _)) = listener.accept().await {
                crate::rt::spawn(async move {
                    let _held = socket;
                    std::future::pending::<()>().await;
                });
            }
        });
        Url::parse(&format!("http://127.0.0.1:{port}")).unwrap()
    }

    #[test]
    fn the_hosts_detection_probes_are_loopback() {
        // A credential may go to every probed name; the wasm32 list is asserted where it
        // runs (web-executor-link-test/tests/endpoint_scan.rs).
        #[cfg(not(target_arch = "wasm32"))]
        assert_eq!(HOSTS, ["127.0.0.1", "[::1]"]);
        for host in HOSTS {
            assert!(
                crate::ai_service::providers::http::is_transport_safe(
                    &Url::parse(&format!("http://{host}:1")).unwrap()
                ),
                "{host}"
            );
        }
    }

    #[tokio::test]
    async fn ollama_is_recognised_by_its_version_answer_and_lists_its_models() {
        let server = serving(&[
            ("GET", "/api/version", json!({ "version": "0.12.0" })),
            (
                "GET",
                "/api/tags",
                json!({ "models": [{ "name": "qwen3:8b" }] }),
            ),
            (
                "POST",
                "/api/show",
                json!({ "capabilities": ["completion"] }),
            ),
        ])
        .await;
        let found = classify(Url::parse(&server.url()).unwrap())
            .await
            .0
            .unwrap();
        assert_eq!(found.kind, EndpointKind::Ollama);
        assert_eq!(found.served_models, vec!["qwen3:8b"]);
        assert_eq!(found.capabilities, vec![AiCapability::Chat]);
    }

    #[tokio::test]
    async fn llama_server_is_recognised_by_props() {
        let server = serving(&[
            (
                "GET",
                "/props",
                json!({ "default_generation_settings": { "n_ctx": 4096 } }),
            ),
            (
                "GET",
                "/v1/models",
                json!({ "data": [{ "id": "gemma-3-4b" }] }),
            ),
        ])
        .await;
        assert_eq!(kind_of(&server).await, Some(EndpointKind::LlamaServer));
    }

    #[tokio::test]
    async fn vllm_speaches_and_other_openai_servers_are_told_apart_by_their_listing() {
        let vllm = serving(&[(
            "GET",
            "/v1/models",
            json!({ "data": [{ "id": "Qwen/Qwen3-8B", "owned_by": "vllm" }] }),
        )])
        .await;
        assert_eq!(kind_of(&vllm).await, Some(EndpointKind::Vllm));

        let speaches = serving(&[(
            "GET",
            "/v1/models",
            json!({ "data": [{ "id": "Systran/faster-whisper-small" }, { "id": "speaches-ai/Kokoro-82M" }] }),
        )])
        .await;
        let found = classify(Url::parse(&speaches.url()).unwrap())
            .await
            .0
            .unwrap();
        assert_eq!(found.kind, EndpointKind::OpenAiAudio);
        assert_eq!(
            found.capabilities,
            vec![AiCapability::Transcription, AiCapability::Speech]
        );

        let other = serving(&[(
            "GET",
            "/v1/models",
            json!({ "data": [{ "id": "mistral" }] }),
        )])
        .await;
        assert_eq!(kind_of(&other).await, Some(EndpointKind::OpenAiCompatible));
    }

    #[tokio::test]
    async fn a_server_that_is_no_model_server_or_a_closed_port_is_not_detected() {
        let web = serving(&[("GET", "/", json!({ "hello": "world" }))]).await;
        assert_eq!(kind_of(&web).await, None);
        assert_eq!(kind_of_url("http://127.0.0.1:1").await, None);
    }

    async fn kind_of_url(url: &str) -> Option<EndpointKind> {
        classify(Url::parse(url).unwrap()).await.0.map(|e| e.kind)
    }

    #[tokio::test]
    async fn the_scan_reports_what_every_probe_saw() {
        let ollama = serving(&[
            ("GET", "/api/version", json!({ "version": "0.12.0" })),
            ("GET", "/api/tags", json!({ "models": [] })),
        ])
        .await;
        // An HTTP server that is no model server: no mock answers the probe paths.
        let web = serving(&[]).await;
        let hung = hung_port().await;
        let closed = Url::parse("http://127.0.0.1:1").unwrap();

        let scan = detect_on(vec![
            Url::parse(&ollama.url()).unwrap(),
            Url::parse(&web.url()).unwrap(),
            closed,
            hung,
        ])
        .await;

        assert_eq!(scan.endpoints.len(), 1);
        assert_eq!(scan.endpoints[0].kind, EndpointKind::Ollama);
        assert_eq!(
            scan.probes.iter().map(|p| p.state).collect::<Vec<_>>(),
            vec![
                EndpointProbeState::Answered, // the model server
                EndpointProbeState::Answered, // HTTP, but not one
                EndpointProbeState::Refused,  // the closed port
                EndpointProbeState::Silent,   // took the connection, never answered
            ]
        );
        assert_eq!(scan.probes[0].base_url, Url::parse(&ollama.url()).unwrap());
    }

    #[tokio::test]
    async fn detection_keeps_one_answer_per_server_and_skips_silent_ports() {
        let ollama = serving(&[
            ("GET", "/api/version", json!({ "version": "0.12.0" })),
            ("GET", "/api/tags", json!({ "models": [] })),
        ])
        .await;
        let url = Url::parse(&ollama.url()).unwrap();
        let scan = detect_on(vec![
            url.clone(),
            url.clone(),
            Url::parse("http://127.0.0.1:1").unwrap(),
        ])
        .await;
        assert_eq!(scan.endpoints.len(), 1);
        assert_eq!(scan.endpoints[0].base_url, url);
        assert_eq!(
            scan.endpoints[0].capabilities,
            EndpointKind::Ollama.default_capabilities()
        );
    }
}
