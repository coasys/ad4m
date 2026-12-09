//! The web app the executor serves next to its API (`ui_dir`, `--ui-dir`): the files of a
//! static build, with `index.html` for every other path so the app can route it.
//!
//! This is the router's fallback, so every API route wins over a file of the same name. The
//! files are public: no credential is read, and everything under the folder can be fetched.

use axum::{
    body::Body,
    http::{header, Method, StatusCode, Uri},
    response::{IntoResponse, Response},
};
use percent_encoding::percent_decode_str;
use std::path::{Component, Path, PathBuf};
use tokio_util::io::ReaderStream;

/// First path segments that belong to the API: an unknown path under one is a 404, not the app.
const API_SEGMENTS: [&str; 5] = ["api", "v1", "health", "metrics", "internal"];

/// Where a build puts its content-hashed files (Vite's `assets/`). A missing one is a 404, not
/// `index.html`: a tab loaded before a new build asks for a chunk that is gone, and a page
/// answered with 200 where it wanted a script hides that.
const ASSETS_SEGMENT: &str = "assets";

const INDEX: &str = "index.html";

/// Answers a request no route matched from the web build in `root`.
pub(super) async fn serve(root: &Path, method: Method, uri: Uri) -> Response {
    if method != Method::GET && method != Method::HEAD {
        return StatusCode::NOT_FOUND.into_response();
    }
    let Some(segments) = segments(uri.path()) else {
        return StatusCode::NOT_FOUND.into_response();
    };
    let first = segments.first().map(String::as_str);
    if first.is_some_and(|first| API_SEGMENTS.contains(&first)) {
        return StatusCode::NOT_FOUND.into_response();
    }
    let file = segments
        .iter()
        .fold(root.to_path_buf(), |path, segment| path.join(segment));
    if let Some(response) = file_response(file).await {
        return response;
    }
    if first == Some(ASSETS_SEGMENT) {
        return StatusCode::NOT_FOUND.into_response();
    }
    file_response(root.join(INDEX))
        .await
        .unwrap_or_else(|| StatusCode::NOT_FOUND.into_response())
}

/// The percent-decoded segments of `path`, or `None` when one of them is not a plain file name
/// (`..`, a backslash, a NUL, a drive prefix): joined to the root they could name a file
/// outside it. Decoding comes first, so an encoded `/` or `.` is checked too.
fn segments(path: &str) -> Option<Vec<String>> {
    let decoded = percent_decode_str(path).decode_utf8().ok()?;
    decoded
        .split('/')
        .filter(|segment| !segment.is_empty())
        .map(|segment| {
            let mut components = Path::new(segment).components();
            let plain = matches!(
                (components.next(), components.next()),
                (Some(Component::Normal(_)), None)
            );
            (plain && !segment.contains(['\\', '\0'])).then(|| segment.to_string())
        })
        .collect()
}

/// The file at `path` with its type and length, streamed; `None` when no file is there.
async fn file_response(path: PathBuf) -> Option<Response> {
    let file = tokio::fs::File::open(&path).await.ok()?;
    let metadata = file.metadata().await.ok()?;
    if !metadata.is_file() {
        return None;
    }
    let content_type = mime_guess::from_path(&path).first_or_octet_stream();
    Some(
        (
            [
                (header::CONTENT_TYPE, content_type.as_ref().to_string()),
                (header::CONTENT_LENGTH, metadata.len().to_string()),
            ],
            Body::from_stream(ReaderStream::new(file)),
        )
            .into_response(),
    )
}
