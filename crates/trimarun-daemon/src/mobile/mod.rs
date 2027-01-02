pub mod http_server;
pub mod qr_render;
pub mod token_store;

use std::convert::Infallible;
use std::path::PathBuf;
use std::sync::{Arc, RwLock};

use anyhow::{Context, Result};
use hyper::server::conn::http1;
use hyper::service::service_fn;
use hyper_util::rt::TokioIo;
use tokio::net::TcpListener;
use tokio::sync::Mutex;
use tokio::task::JoinHandle;
use trimarun_protocol::MobilePairingInfo;

use crate::config::MobileConfig;
use crate::server::DaemonServer;

pub use qr_render::{detect_preferred_host_ip, render_qr};
pub use token_store::{constant_time_eq, generate_capability_token};

#[derive(Clone)]
pub struct MobileController {
    inner: Arc<MobileState>,
}

struct MobileState {
    token_path: PathBuf,
    token: RwLock<String>,
    runtime: Mutex<MobileRuntime>,
    defaults: MobileConfig,
}

struct MobileRuntime {
    running: bool,
    bind_addr: String,
    host: String,
    port: u16,
    task: Option<JoinHandle<()>>,
}

impl MobileController {
    pub fn new(token_path: PathBuf, defaults: MobileConfig) -> Result<Self> {
        let token = token_store::load_or_create_token(&token_path)?;
        let host = defaults
            .public_host
            .clone()
            .unwrap_or_else(detect_preferred_host_ip);
        let bind_addr = defaults
            .bind_addr
            .clone()
            .unwrap_or_else(|| format!("0.0.0.0:{}", defaults.port));
        Ok(Self {
            inner: Arc::new(MobileState {
                token_path,
                token: RwLock::new(token),
                runtime: Mutex::new(MobileRuntime {
                    running: false,
                    bind_addr,
                    host,
                    port: defaults.port,
                    task: None,
                }),
                defaults,
            }),
        })
    }

    pub fn current_token(&self) -> String {
        self.inner
            .token
            .read()
            .map(|g| g.clone())
            .unwrap_or_default()
    }

    pub fn rotate_token(&self) -> Result<String> {
        let fresh = generate_capability_token()?;
        token_store::save_token(&self.inner.token_path, &fresh)?;
        if let Ok(mut guard) = self.inner.token.write() {
            *guard = fresh.clone();
        }
        Ok(fresh)
    }

    pub async fn status_summary(&self) -> (bool, Option<String>) {
        let rt = self.inner.runtime.lock().await;
        if rt.running {
            (true, Some(format!("http://{}:{}", rt.host, rt.port)))
        } else {
            (false, None)
        }
    }

    pub async fn ensure_started(
        &self,
        server: DaemonServer,
        bind_override: Option<String>,
        port_override: Option<u16>,
    ) -> Result<()> {
        let mut rt = self.inner.runtime.lock().await;
        if rt.running && bind_override.is_none() && port_override.is_none() {
            return Ok(());
        }
        if let Some(handle) = rt.task.take() {
            handle.abort();
            rt.running = false;
        }

        let port = port_override.unwrap_or(self.inner.defaults.port);
        let bind_addr = bind_override
            .or_else(|| self.inner.defaults.bind_addr.clone())
            .unwrap_or_else(|| format!("0.0.0.0:{port}"));

        let listener = TcpListener::bind(&bind_addr)
            .await
            .with_context(|| format!("failed to bind mobile companion listener on {bind_addr}"))?;
        let local_addr = listener.local_addr()?;
        let actual_port = local_addr.port();

        let host =
            self.inner
                .defaults
                .public_host
                .clone()
                .unwrap_or_else(|| match local_addr.ip() {
                    ip if !ip.is_unspecified() => ip.to_string(),
                    _ => detect_preferred_host_ip(),
                });

        let controller = self.clone();
        let task = tokio::spawn(async move {
            tracing::info!(
                bind = %local_addr,
                host = %host,
                "trimarund mobile companion listening (256-bit capability token auth enforced)"
            );
            loop {
                let Ok((stream, _peer)) = listener.accept().await else {
                    break;
                };
                let srv = server.clone();
                let ctrl = controller.clone();
                tokio::spawn(async move {
                    let io = TokioIo::new(stream);
                    let service = service_fn(move |req| {
                        let srv = srv.clone();
                        let ctrl = ctrl.clone();
                        async move {
                            Ok::<_, Infallible>(http_server::handle_http(req, srv, ctrl).await)
                        }
                    });
                    if let Err(err) = http1::Builder::new().serve_connection(io, service).await {
                        tracing::debug!("mobile companion connection ended: {err}");
                    }
                });
            }
        });

        rt.running = true;
        rt.bind_addr = local_addr.to_string();
        rt.port = actual_port;
        rt.host =
            self.inner
                .defaults
                .public_host
                .clone()
                .unwrap_or_else(|| match local_addr.ip() {
                    ip if !ip.is_unspecified() => ip.to_string(),
                    _ => detect_preferred_host_ip(),
                });
        rt.task = Some(task);
        Ok(())
    }

    pub async fn pairing_info(&self) -> Result<MobilePairingInfo> {
        let rt = self.inner.runtime.lock().await;
        let token = self.current_token();
        let origin = format!("http://{}:{}", rt.host, rt.port);
        let url = format!("{origin}/#token={token}");
        let (qr_unicode, qr_size, qr_modules) = render_qr(&url)?;
        Ok(MobilePairingInfo {
            enabled: rt.running,
            bind_addr: rt.bind_addr.clone(),
            host: rt.host.clone(),
            port: rt.port,
            origin,
            url,
            token,
            qr_unicode,
            qr_size,
            qr_modules,
        })
    }

    pub async fn stop(&self) {
        let mut rt = self.inner.runtime.lock().await;
        if let Some(h) = rt.task.take() {
            h.abort();
        }
        rt.running = false;
    }

    pub(crate) fn verify_token(&self, candidate: &str) -> bool {
        let expected = self.current_token();
        !expected.is_empty() && constant_time_eq(expected.as_bytes(), candidate.as_bytes())
    }
}
