//! The web app on the API port (`ui_dir`): what the router answers with it and without it.

use crate::api::api_router;
use crate::api::auth::AppState;
use axum::body::{to_bytes, Body};
use axum::http::{header, Method, Request, StatusCode};
use axum::Router;
use std::path::Path;
use tempfile::TempDir;
use tower::ServiceExt;

const INDEX: &str = "<!doctype html><title>the app</title>";
const SCRIPT: &str = "console.log('app')";
const SECRET: &str = "outside the ui dir";

/// The paths the API answered outside `/api`, which are all the web app's.
const APP_PATHS: [&str; 5] = [
    "/",
    "/health",
    "/metrics",
    "/internal/shutdown",
    "/v1/models",
];

/// A folder holding a build in `ui/`, with a file under `api/` in it, and a file next to it
/// that must not be served.
fn build() -> TempDir {
    let folder = tempfile::tempdir().unwrap();
    let write = |name: &str, content: &str| {
        let path = folder.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, content).unwrap();
    };
    write("secret.txt", SECRET);
    write("ui/index.html", INDEX);
    write("ui/assets/app-1a2b.js", SCRIPT);
    write("ui/a file.txt", "spaced");
    write("ui/api/v1/ws", "a file of the build");
    write("ui/api/v1/nothing", "a file of the build");
    folder
}

fn router(ui_dir: Option<&Path>) -> Router {
    api_router(AppState {
        admin_credential: Some("test123".into()),
        ui_dir: ui_dir.map(Path::to_path_buf),
    })
}

/// Status, content type and body of one request.
async fn send(app: &Router, method: Method, path: &str) -> (StatusCode, String, String) {
    let request = Request::builder()
        .method(method)
        .uri(path)
        .body(Body::empty())
        .unwrap();
    let response = app.clone().oneshot(request).await.unwrap();
    let status = response.status();
    let content_type = response
        .headers()
        .get(header::CONTENT_TYPE)
        .map(|value| value.to_str().unwrap().to_string())
        .unwrap_or_default();
    let body = to_bytes(response.into_body(), usize::MAX).await.unwrap();
    (
        status,
        content_type,
        String::from_utf8(body.to_vec()).unwrap(),
    )
}

async fn get(app: &Router, path: &str) -> (StatusCode, String, String) {
    send(app, Method::GET, path).await
}

#[tokio::test]
async fn the_files_of_the_build_are_served_with_their_type() {
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));

    for path in ["/", "/index.html"] {
        let (status, content_type, body) = get(&app, path).await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, INDEX), "{path}");
        assert_eq!(content_type, "text/html", "{path}");
    }
    let (status, content_type, body) = get(&app, "/assets/app-1a2b.js?v=1").await;
    assert_eq!((status, body.as_str()), (StatusCode::OK, SCRIPT));
    assert!(content_type.ends_with("/javascript"), "{content_type}");
    let (status, _, body) = get(&app, "/a%20file.txt").await;
    assert_eq!((status, body.as_str()), (StatusCode::OK, "spaced"));

    let (status, content_type, body) = send(&app, Method::HEAD, "/").await;
    assert_eq!((status, body.as_str()), (StatusCode::OK, ""));
    assert_eq!(content_type, "text/html");
}

#[tokio::test]
async fn a_path_that_is_no_file_answers_the_index_for_the_app_to_route() {
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));

    for path in [
        "/join/space.one?host=https%3A%2F%2Fexecutor.example",
        "/space/abc/post/1",
        "/assets-of-mine",
        "/apiary",
    ] {
        let (status, _, body) = get(&app, path).await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, INDEX), "{path}");
    }
    // A chunk of an earlier build, and a request that is no read.
    let (status, _, body) = get(&app, "/assets/app-0000.js").await;
    assert_eq!((status, body.as_str()), (StatusCode::NOT_FOUND, ""));
    let (status, _, body) = send(&app, Method::POST, "/space/abc").await;
    assert_eq!((status, body.as_str()), (StatusCode::NOT_FOUND, ""));
}

#[tokio::test]
async fn every_api_route_is_under_api_v1() {
    let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let folder = build();
    let with = router(Some(&folder.path().join("ui")));
    let without = router(None);

    for app in [&with, &without] {
        let (status, _, body) = get(app, "/api/v1/health").await;
        assert_eq!(
            (status, body.as_str()),
            (StatusCode::OK, r#"{"status":"ok"}"#)
        );

        let (status, content_type, body) = get(app, "/api/v1").await;
        assert_eq!(status, StatusCode::OK);
        assert_eq!(content_type, "application/json");
        let info: serde_json::Value = serde_json::from_str(&body).unwrap();
        assert_eq!(
            info,
            serde_json::json!({
                "name": "AD4M Executor",
                "version": *crate::globals::AD4M_VERSION,
                "ws": "/api/v1/ws"
            })
        );

        // The operator reads the metrics; a token that opens no session does not.
        let metrics = |token: &'static str| {
            let request = Request::builder()
                .uri("/api/v1/metrics")
                .header(header::AUTHORIZATION, format!("Bearer {token}"))
                .body(Body::empty())
                .unwrap();
            app.clone().oneshot(request)
        };
        let response = metrics("test123").await.unwrap();
        assert_eq!(response.status(), StatusCode::OK);
        assert_eq!(
            response.headers()[header::CONTENT_TYPE],
            crate::api::metrics::CONTENT_TYPE
        );
        let response = metrics("not-the-credential").await.unwrap();
        assert_eq!(response.status(), StatusCode::UNAUTHORIZED);

        // Without the internal token the executor refuses, and stays up.
        let (status, _, _) = send(app, Method::POST, "/api/v1/internal/shutdown").await;
        assert_eq!(status, StatusCode::UNAUTHORIZED);

        let (status, content_type, _) = get(app, "/api/v1/openai/v1/models").await;
        assert_ne!(status, StatusCode::NOT_FOUND);
        assert_eq!(content_type, "application/json");
    }

    // A route wins over a file of the build with its name.
    assert_eq!(
        get(&with, "/api/v1/ws").await,
        get(&without, "/api/v1/ws").await
    );
}

#[tokio::test]
async fn an_unknown_path_under_api_is_never_the_app() {
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));

    // Not even a file of the build.
    for path in [
        "/api",
        "/api/v1/nothing",
        "/api/v1/openai/v1/nothing",
        "/api/health",
        "/%61pi/v1/nothing",
    ] {
        let (status, _, body) = get(&app, path).await;
        assert_eq!(
            (status, body.as_str()),
            (StatusCode::NOT_FOUND, ""),
            "{path}"
        );
    }
}

#[tokio::test]
async fn every_path_outside_api_is_the_apps() {
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));

    for path in APP_PATHS {
        let (status, _, body) = get(&app, path).await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, INDEX), "{path}");
        let (status, _, body) = send(&app, Method::POST, path).await;
        assert_eq!(
            (status, body.as_str()),
            (StatusCode::NOT_FOUND, ""),
            "POST {path}"
        );
    }

    // A file of the build with one of these names is served.
    std::fs::write(folder.path().join("ui/health"), "the app's health").unwrap();
    let (status, _, body) = get(&app, "/health").await;
    assert_eq!(
        (status, body.as_str()),
        (StatusCode::OK, "the app's health")
    );
}

#[tokio::test]
async fn nothing_outside_the_ui_dir_is_served() {
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));
    let absolute = folder.path().join("secret.txt");

    for path in [
        "/../secret.txt".to_string(),
        "/%2e%2e/secret.txt".to_string(),
        "/assets/..%2f..%2fsecret.txt".to_string(),
        "/..%5csecret.txt".to_string(),
        format!("/%2f{}", absolute.display()),
    ] {
        let (_, _, body) = get(&app, &path).await;
        assert!(!body.contains(SECRET), "{path}");
    }
    let (status, _, _) = get(&app, "/%2e%2e/secret.txt").await;
    assert_eq!(status, StatusCode::NOT_FOUND);
}

#[tokio::test]
async fn without_a_ui_dir_nothing_outside_api_answers() {
    let app = router(None);

    for path in APP_PATHS.into_iter().chain(["/join/space"]) {
        for method in [Method::GET, Method::POST] {
            let (status, _, body) = send(&app, method.clone(), path).await;
            assert_eq!(
                (status, body.as_str()),
                (StatusCode::NOT_FOUND, ""),
                "{method} {path}"
            );
        }
    }
}
