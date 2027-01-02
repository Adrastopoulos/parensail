use std::convert::Infallible;
use std::time::Duration;

use futures_util::stream;
use http_body_util::combinators::BoxBody;
use http_body_util::{BodyExt, Full, StreamBody};
use hyper::body::{Bytes, Frame, Incoming};
use hyper::header::{AUTHORIZATION, CACHE_CONTROL, CONTENT_TYPE};
use hyper::{Method, Request, Response, StatusCode};
use serde_json::json;
use tokio::sync::mpsc;
use trimarun_protocol::ClientRequest;

use super::MobileController;
use crate::server::DaemonServer;

const INDEX_HTML: &str = include_str!("assets/index.html");
const STYLES_CSS: &str = include_str!("assets/styles.css");
const APP_JS: &str = include_str!("assets/app.js");

const MANIFEST_JSON: &str = r##"{
  "name": "Trimarun",
  "short_name": "Trimarun",
  "start_url": "/",
  "display": "standalone",
  "background_color": "#0b0f17",
  "theme_color": "#0b0f17",
  "icons": [
    {
      "src": "/icon.svg",
      "sizes": "any",
      "type": "image/svg+xml",
      "purpose": "any maskable"
    }
  ]
}"##;

const ICON_SVG: &str = r##"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 128 128">
  <rect width="128" height="128" rx="28" fill="#0b0f17"/>
  <rect x="14" y="14" width="100" height="100" rx="20" fill="#111722" stroke="#58a6ff" stroke-width="5"/>
  <path d="M36 42h56M64 42v46M44 64l20 24 20-24" fill="none" stroke="#e6edf3" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"/>
  <circle cx="90" cy="42" r="7" fill="#3fb950"/>
</svg>"##;

type RespBody = BoxBody<Bytes, Infallible>;

fn full_body(bytes: impl Into<Bytes>) -> RespBody {
    Full::new(bytes.into()).boxed()
}

fn text_response(
    status: StatusCode,
    content_type: &str,
    body: impl Into<Bytes>,
) -> Response<RespBody> {
    Response::builder()
        .status(status)
        .header(CONTENT_TYPE, content_type)
        .header(CACHE_CONTROL, "no-store")
        .header("x-content-type-options", "nosniff")
        .header("referrer-policy", "no-referrer")
        .body(full_body(body))
        .unwrap()
}

fn extract_request_token(req: &Request<Incoming>) -> Option<String> {
    if let Some(val) = req
        .headers()
        .get(AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        && let Some(tok) = val
            .strip_prefix("Bearer ")
            .or_else(|| val.strip_prefix("bearer "))
    {
        return Some(tok.trim().to_string());
    }
    if let Some(query) = req.uri().query() {
        for pair in query.split('&') {
            if let Some((k, v)) = pair.split_once('=')
                && k == "token"
            {
                return Some(percent_decode(v));
            }
        }
    }
    None
}

fn percent_decode(s: &str) -> String {
    let bytes = s.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%'
            && i + 2 < bytes.len()
            && let (Some(hi), Some(lo)) = (hex_val(bytes[i + 1]), hex_val(bytes[i + 2]))
        {
            out.push((hi << 4) | lo);
            i += 3;
            continue;
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}

fn hex_val(b: u8) -> Option<u8> {
    match b {
        b'0'..=b'9' => Some(b - b'0'),
        b'a'..=b'f' => Some(b - b'a' + 10),
        b'A'..=b'F' => Some(b - b'A' + 10),
        _ => None,
    }
}

pub async fn handle_http(
    req: Request<Incoming>,
    server: DaemonServer,
    ctrl: MobileController,
) -> Response<RespBody> {
    let path = req.uri().path();
    let method = req.method().clone();

    match (method, path) {
        (Method::GET, "/" | "/index.html") => {
            text_response(StatusCode::OK, "text/html; charset=utf-8", INDEX_HTML)
        }
        (Method::GET, "/styles.css") => {
            text_response(StatusCode::OK, "text/css; charset=utf-8", STYLES_CSS)
        }
        (Method::GET, "/app.js") => text_response(
            StatusCode::OK,
            "application/javascript; charset=utf-8",
            APP_JS,
        ),
        (Method::GET, "/manifest.webmanifest") => text_response(
            StatusCode::OK,
            "application/manifest+json; charset=utf-8",
            MANIFEST_JSON,
        ),
        (Method::GET, "/icon.svg") => {
            text_response(StatusCode::OK, "image/svg+xml; charset=utf-8", ICON_SVG)
        }
        (Method::GET, "/api/events") => handle_sse(req, server, ctrl),
        (Method::POST, "/api/rpc") => handle_rpc(req, server, ctrl).await,
        _ => text_response(StatusCode::NOT_FOUND, "text/plain", "not found"),
    }
}

fn handle_sse(
    req: Request<Incoming>,
    server: DaemonServer,
    ctrl: MobileController,
) -> Response<RespBody> {
    let Some(tok) = extract_request_token(&req) else {
        return text_response(
            StatusCode::UNAUTHORIZED,
            "application/json",
            r#"{"ok":false,"error":"missing capability token"}"#,
        );
    };
    if !ctrl.verify_token(&tok) {
        return text_response(
            StatusCode::UNAUTHORIZED,
            "application/json",
            r#"{"ok":false,"error":"invalid capability token"}"#,
        );
    }

    let mut rx = server.events.subscribe();
    let (tx, rx_frames) = mpsc::channel::<Result<Frame<Bytes>, Infallible>>(128);
    tokio::spawn(async move {
        let _ = tx
            .send(Ok(Frame::data(Bytes::from_static(b": connected\n\n"))))
            .await;
        let mut ticker = tokio::time::interval(Duration::from_secs(15));
        loop {
            tokio::select! {
                ev = rx.recv() => {
                    match ev {
                        Ok(event) => {
                            if let Ok(payload) = serde_json::to_string(&event) {
                                let frame = format!("data: {payload}\n\n");
                                if tx.send(Ok(Frame::data(Bytes::from(frame)))).await.is_err() {
                                    break;
                                }
                            }
                        }
                        Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                        Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                    }
                }
                _ = ticker.tick() => {
                    if tx.send(Ok(Frame::data(Bytes::from_static(b": ping\n\n")))).await.is_err() {
                        break;
                    }
                }
            }
        }
    });

    let s = stream::unfold(rx_frames, |mut rx| async move {
        rx.recv().await.map(|item| (item, rx))
    });
    Response::builder()
        .status(StatusCode::OK)
        .header(CONTENT_TYPE, "text/event-stream; charset=utf-8")
        .header(CACHE_CONTROL, "no-store")
        .header("x-accel-buffering", "no")
        .body(StreamBody::new(s).boxed())
        .unwrap()
}

async fn handle_rpc(
    req: Request<Incoming>,
    server: DaemonServer,
    ctrl: MobileController,
) -> Response<RespBody> {
    let Some(tok) = extract_request_token(&req) else {
        return text_response(
            StatusCode::UNAUTHORIZED,
            "application/json",
            r#"{"ok":false,"error":"missing capability token"}"#,
        );
    };
    if !ctrl.verify_token(&tok) {
        return text_response(
            StatusCode::UNAUTHORIZED,
            "application/json",
            r#"{"ok":false,"error":"invalid capability token"}"#,
        );
    }
    let body_bytes = match req.into_body().collect().await {
        Ok(c) => c.to_bytes(),
        Err(err) => {
            return text_response(
                StatusCode::BAD_REQUEST,
                "application/json",
                json!({ "ok": false, "error": err.to_string() }).to_string(),
            );
        }
    };
    let rpc_req: ClientRequest = match serde_json::from_slice(&body_bytes) {
        Ok(r) => r,
        Err(err) => {
            return text_response(
                StatusCode::BAD_REQUEST,
                "application/json",
                json!({ "ok": false, "error": format!("invalid RPC payload: {err}") }).to_string(),
            );
        }
    };
    if matches!(rpc_req, ClientRequest::MobilePairing { .. }) {
        return text_response(
            StatusCode::FORBIDDEN,
            "application/json",
            r#"{"ok":false,"error":"pairing management is local-only"}"#,
        );
    }
    match server.dispatch_core(rpc_req).await {
        Ok(val) => text_response(
            StatusCode::OK,
            "application/json",
            json!({ "ok": true, "result": val }).to_string(),
        ),
        Err(err) => text_response(
            StatusCode::OK,
            "application/json",
            json!({ "ok": false, "error": err.to_string() }).to_string(),
        ),
    }
}
