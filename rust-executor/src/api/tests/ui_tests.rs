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

/// A folder holding a build in `ui/`, with files named like API routes in it, and a file next
/// to it that must not be served.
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
    for shadow in ["health", "metrics", "v1/models", "api/v1/ws"] {
        write(&format!("ui/{shadow}"), "a file of the build");
    }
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
async fn the_api_wins_over_files_and_over_the_index() {
    let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
    let folder = build();
    let app = router(Some(&folder.path().join("ui")));
    let without = router(None);

    // Every API route answers as it does with no web app, though the build has such files.
    for path in ["/health", "/metrics", "/v1/models", "/api/v1/ws"] {
        let answer = get(&app, path).await;
        assert_eq!(answer, get(&without, path).await, "{path}");
        assert!(!answer.2.contains("a file of the build"), "{path}");
    }
    assert!(get(&app, "/health").await.2.contains(r#""status":"ok""#));

    // An unknown path of the API is not the app.
    for path in [
        "/api",
        "/api/v1/nothing",
        "/api/v1/openai/v1/nothing",
        "/v1/nothing",
        "/health/nothing",
        "/internal/nothing",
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
async fn without_a_ui_dir_the_root_is_the_info_endpoint() {
    let app = router(None);

    let (status, content_type, body) = get(&app, "/").await;
    assert_eq!(status, StatusCode::OK);
    assert_eq!(content_type, "application/json");
    let info: serde_json::Value = serde_json::from_str(&body).unwrap();
    assert_eq!(
        info,
        serde_json::json!({
            "name": "AD4M Executor",
            "version": *crate::globals::AD4M_VERSION,
            "api": "/api/v1",
            "transport": "websocket",
            "ws": "/api/v1/ws"
        })
    );
    let (status, _, _) = get(&app, "/join/space").await;
    assert_eq!(status, StatusCode::NOT_FOUND);
}
