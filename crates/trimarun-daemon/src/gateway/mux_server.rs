use std::net::SocketAddr;
use std::sync::Arc;
use std::time::Duration;

use anyhow::Result;
use futures_util::TryStreamExt;
use http_body_util::{BodyExt, Full, StreamBody, combinators::BoxBody};
use hyper::body::{Bytes, Frame, Incoming};
use hyper::header::{HeaderName, HeaderValue};
use hyper::service::service_fn;
use hyper::{Request, Response, StatusCode};
use hyper_util::rt::TokioIo;
use tokio::net::TcpListener;

use super::auth_provider::{GatewayProfileConfig, HeaderSource};
use super::quota_tracker::QuotaTracker;

pub struct LocalGatewayMux {
    pub local_base_url: String,
    pub addr: SocketAddr,
    task: tokio::task::JoinHandle<()>,
}

impl Drop for LocalGatewayMux {
    fn drop(&mut self) {
        self.task.abort();
    }
}

impl LocalGatewayMux {
    pub async fn start(cfg: GatewayProfileConfig) -> Result<Self> {
        Self::start_with_quota("default".to_string(), cfg, None).await
    }

    pub async fn start_with_quota(
        provider_name: String,
        cfg: GatewayProfileConfig,
        quota: Option<QuotaTracker>,
    ) -> Result<Self> {
        let listener = TcpListener::bind("127.0.0.1:0").await?;
        let addr = listener.local_addr()?;
        let local_base_url = format!("http://127.0.0.1:{}", addr.port());

        let http = reqwest::Client::builder()
            .connect_timeout(Duration::from_secs(15))
            .build()?;
        let source = Arc::new(HeaderSource::new(cfg.clone(), http.clone()));
        let llm_upstream = Arc::new(cfg.llm_upstream.trim_end_matches('/').to_string());
        let mcp_upstream = Arc::new(
            cfg.mcp_upstream
                .as_ref()
                .map(|u| u.trim_end_matches('/').to_string()),
        );
        let provider = Arc::new(provider_name);

        let task = tokio::spawn(async move {
            loop {
                let Ok((stream, _)) = listener.accept().await else {
                    break;
                };
                let io = TokioIo::new(stream);
                let http = http.clone();
                let source = source.clone();
                let llm_upstream = llm_upstream.clone();
                let mcp_upstream = mcp_upstream.clone();
                let quota = quota.clone();
                let provider = provider.clone();

                tokio::spawn(async move {
                    let svc = service_fn(move |req: Request<Incoming>| {
                        proxy_request(
                            req,
                            http.clone(),
                            source.clone(),
                            llm_upstream.clone(),
                            mcp_upstream.clone(),
                            quota.clone(),
                            provider.clone(),
                        )
                    });
                    if let Err(err) = hyper::server::conn::http1::Builder::new()
                        .serve_connection(io, svc)
                        .await
                    {
                        tracing::debug!("gateway proxy connection ended: {err}");
                    }
                });
            }
        });

        Ok(Self {
            local_base_url,
            addr,
            task,
        })
    }
}

type ProxyBody = BoxBody<Bytes, std::io::Error>;

fn full_body(bytes: Bytes) -> ProxyBody {
    Full::new(bytes).map_err(|never| match never {}).boxed()
}

fn error_response(status: StatusCode, msg: &str) -> Response<ProxyBody> {
    Response::builder()
        .status(status)
        .header("content-type", "text/plain; charset=utf-8")
        .body(full_body(Bytes::from(msg.to_string())))
        .unwrap()
}

async fn proxy_request(
    req: Request<Incoming>,
    http: reqwest::Client,
    source: Arc<HeaderSource>,
    llm_upstream: Arc<String>,
    mcp_upstream: Arc<Option<String>>,
    quota: Option<QuotaTracker>,
    provider: Arc<String>,
) -> std::result::Result<Response<ProxyBody>, hyper::Error> {
    let method = req.method().clone();
    let path_and_query = req
        .uri()
        .path_and_query()
        .map(|pq| pq.as_str())
        .unwrap_or("/");

    let target_url = if let Some(rest) = path_and_query.strip_prefix("/mcp") {
        match mcp_upstream.as_deref() {
            Some(base) => format!("{base}{rest}"),
            None => {
                return Ok(error_response(
                    StatusCode::NOT_FOUND,
                    "No mcp_upstream configured",
                ));
            }
        }
    } else {
        format!("{llm_upstream}{path_and_query}")
    };

    let incoming_headers = req.headers().clone();
    let body_bytes = match req.into_body().collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(err) => {
            return Ok(error_response(
                StatusCode::BAD_REQUEST,
                &format!("failed to read request body: {err}"),
            ));
        }
    };

    let mut attempt = 0u8;
    loop {
        let force_refresh = attempt > 0;
        let dyn_headers = match source.get_headers(force_refresh).await {
            Ok(h) => h,
            Err(err) => {
                return Ok(error_response(
                    StatusCode::BAD_GATEWAY,
                    &format!("gateway auth failed: {err}"),
                ));
            }
        };

        let Ok(req_method) = reqwest::Method::from_bytes(method.as_str().as_bytes()) else {
            return Ok(error_response(
                StatusCode::METHOD_NOT_ALLOWED,
                "unsupported method",
            ));
        };

        let mut builder = http.request(req_method, &target_url);
        for (name, value) in incoming_headers.iter() {
            let lname = name.as_str().to_ascii_lowercase();
            if matches!(
                lname.as_str(),
                "host" | "connection" | "content-length" | "transfer-encoding"
            ) {
                continue;
            }
            if let Ok(v) = value.to_str() {
                builder = builder.header(name.as_str(), v);
            }
        }
        for (k, v) in &dyn_headers {
            builder = builder.header(k.as_str(), v.as_str());
        }
        if !body_bytes.is_empty() {
            builder = builder.body(body_bytes.clone());
        }

        let upstream = match builder.send().await {
            Ok(r) => r,
            Err(err) => {
                return Ok(error_response(
                    StatusCode::BAD_GATEWAY,
                    &format!("upstream request failed: {err}"),
                ));
            }
        };

        if upstream.status().as_u16() == 401 && attempt == 0 {
            attempt += 1;
            continue;
        }

        let status_code = upstream.status().as_u16();
        let headers_clone = upstream.headers().clone();

        if status_code == 429 || status_code == 402 {
            let err_bytes = upstream.bytes().await.unwrap_or_default();
            let err_text = String::from_utf8_lossy(&err_bytes).into_owned();
            if let Some(ref qt) = quota {
                qt.record_response(&provider, status_code, &headers_clone, Some(&err_text));
            }
            let status = StatusCode::from_u16(status_code).unwrap_or(StatusCode::TOO_MANY_REQUESTS);
            let mut resp_builder = Response::builder().status(status);
            copy_headers(&headers_clone, &mut resp_builder);
            return Ok(resp_builder.body(full_body(err_bytes)).unwrap());
        }

        if let Some(ref qt) = quota {
            qt.record_response(&provider, status_code, &headers_clone, None);
        }

        let status = StatusCode::from_u16(status_code).unwrap_or(StatusCode::BAD_GATEWAY);
        let mut resp_builder = Response::builder().status(status);
        copy_headers(&headers_clone, &mut resp_builder);

        let stream = upstream
            .bytes_stream()
            .map_ok(Frame::data)
            .map_err(std::io::Error::other);
        let body: ProxyBody = BodyExt::boxed(StreamBody::new(stream));
        return Ok(resp_builder.body(body).unwrap());
    }
}

fn copy_headers(src: &reqwest::header::HeaderMap, dst: &mut hyper::http::response::Builder) {
    for (name, value) in src {
        let lname = name.as_str().to_ascii_lowercase();
        if matches!(lname.as_str(), "transfer-encoding" | "connection") {
            continue;
        }
        if let (Ok(hn), Ok(hv)) = (
            HeaderName::from_bytes(name.as_str().as_bytes()),
            HeaderValue::from_bytes(value.as_bytes()),
        ) {
            *dst = std::mem::take(dst).header(hn, hv);
        }
    }
}
