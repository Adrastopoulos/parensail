pub mod dispatch;
pub mod dispatch_ext;

use std::path::Path;
use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::net::{TcpListener, UnixListener};
use tokio::sync::{Mutex, broadcast};
use trimarun_protocol::{ClientRequest, DaemonEvent, RpcRequestEnvelope, ServerMessage};

use crate::mcp::WorkspaceMcpServer;
use crate::mobile::MobileController;
use crate::orchestrator::Orchestrator;
use crate::terminal::TerminalManager;

#[derive(Clone)]
pub struct DaemonServer {
    pub orch: Orchestrator,
    pub terminals: TerminalManager,
    pub events: broadcast::Sender<DaemonEvent>,
    pub mobile: MobileController,
    mcp: Arc<Mutex<Option<WorkspaceMcpServer>>>,
}

impl DaemonServer {
    pub fn new(orch: Orchestrator, terminals: TerminalManager) -> Self {
        let events = orch.events.clone();
        let mobile =
            MobileController::new(orch.config.mobile_token_path(), orch.config.mobile.clone())
                .expect("initialize mobile companion controller");
        Self {
            orch,
            terminals,
            events,
            mobile,
            mcp: Arc::new(Mutex::new(None)),
        }
    }

    pub async fn start_mcp_server(&self) -> Result<String> {
        let mut guard = self.mcp.lock().await;
        if let Some(ref existing) = *guard {
            return Ok(existing.url.clone());
        }
        let srv = WorkspaceMcpServer::start(self.orch.symbolic.clone(), self.orch.plugins.clone())
            .await?;
        let url = srv.url.clone();
        self.orch.set_mcp_url(url.clone());
        *guard = Some(srv);
        Ok(url)
    }

    pub async fn maybe_start_mobile(&self) -> Result<()> {
        if self.orch.config.mobile.enabled {
            self.mobile.ensure_started(self.clone(), None, None).await?;
        }
        Ok(())
    }

    pub async fn run_unix(&self, socket_path: &Path) -> Result<()> {
        if let Some(parent) = socket_path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        if socket_path.exists() {
            let _ = std::fs::remove_file(socket_path);
        }
        let listener = UnixListener::bind(socket_path)?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let _ = std::fs::set_permissions(socket_path, std::fs::Permissions::from_mode(0o600));
        }

        tracing::info!(socket = %socket_path.display(), "trimarund listening on Unix socket");

        loop {
            let (stream, _) = listener.accept().await?;
            let server = self.clone();
            tokio::spawn(async move {
                if let Err(err) = server.handle_stream(stream).await {
                    tracing::debug!("client connection closed: {err}");
                }
            });
        }
    }

    pub async fn run_tcp(&self, addr: &str) -> Result<()> {
        let listener = TcpListener::bind(addr).await?;
        tracing::info!(%addr, "trimarund listening on TCP");
        loop {
            let (stream, _) = listener.accept().await?;
            let server = self.clone();
            tokio::spawn(async move {
                if let Err(err) = server.handle_stream(stream).await {
                    tracing::debug!("TCP client connection closed: {err}");
                }
            });
        }
    }

    pub async fn handle_stream<S>(&self, stream: S) -> Result<()>
    where
        S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        let (reader, writer) = tokio::io::split(stream);
        let writer = Arc::new(Mutex::new(writer));
        let mut lines = BufReader::new(reader).lines();
        let mut sub_handle: Option<tokio::task::JoinHandle<()>> = None;

        while let Some(line) = lines.next_line().await? {
            if line.trim().is_empty() {
                continue;
            }
            let env: RpcRequestEnvelope = match serde_json::from_str(&line) {
                Ok(e) => e,
                Err(err) => {
                    let msg = ServerMessage::Response {
                        id: String::new(),
                        ok: false,
                        result: None,
                        error: Some(format!("invalid request JSON: {err}")),
                    };
                    write_msg(&writer, &msg).await?;
                    continue;
                }
            };

            if let ClientRequest::Subscribe { thread_id } = &env.request {
                if let Some(h) = sub_handle.take() {
                    h.abort();
                }
                let mut rx = self.events.subscribe();
                let w = writer.clone();
                let filter = thread_id.clone();
                sub_handle = Some(tokio::spawn(async move {
                    while let Ok(ev) = rx.recv().await {
                        if let Some(ref tid) = filter
                            && !event_matches_thread(&ev, tid)
                        {
                            continue;
                        }
                        let frame = ServerMessage::Event { event: ev };
                        if write_msg(&w, &frame).await.is_err() {
                            break;
                        }
                    }
                }));
                write_msg(
                    &writer,
                    &ServerMessage::Response {
                        id: env.id,
                        ok: true,
                        result: Some(json!({ "subscribed": true })),
                        error: None,
                    },
                )
                .await?;
                continue;
            }

            let response = match self.dispatch(env.request).await {
                Ok(val) => ServerMessage::Response {
                    id: env.id,
                    ok: true,
                    result: Some(val),
                    error: None,
                },
                Err(err) => ServerMessage::Response {
                    id: env.id,
                    ok: false,
                    result: None,
                    error: Some(err.to_string()),
                },
            };
            write_msg(&writer, &response).await?;
        }

        if let Some(h) = sub_handle {
            h.abort();
        }
        Ok(())
    }

    pub async fn dispatch(&self, request: ClientRequest) -> Result<Value> {
        if let ClientRequest::MobilePairing {
            enable,
            rotate,
            port,
            bind_addr,
        } = request
        {
            if rotate {
                self.mobile.rotate_token()?;
            }
            if enable {
                self.mobile
                    .ensure_started(self.clone(), bind_addr, port)
                    .await?;
            }
            let info = self.mobile.pairing_info().await?;
            return Ok(serde_json::to_value(info)?);
        }
        self.dispatch_core(request).await
    }

    pub(crate) fn thread_cwd(&self, thread_id: &str) -> Result<String> {
        let thread = self
            .orch
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
        Ok(thread.cwd)
    }
}

fn event_matches_thread(ev: &DaemonEvent, tid: &str) -> bool {
    match ev {
        DaemonEvent::ThreadUpdated { thread } => thread.id == tid,
        DaemonEvent::ThreadDeleted { thread_id } => thread_id == tid,
        DaemonEvent::MessageCreated { message } => message.thread_id == tid,
        DaemonEvent::MessageDelta { thread_id, .. } => thread_id == tid,
        DaemonEvent::MessageUpdated { message } => message.thread_id == tid,
        DaemonEvent::ToolUpdated { tool_call } => tool_call.thread_id == tid,
        DaemonEvent::ApprovalCreated { approval } => approval.thread_id == tid,
        DaemonEvent::ApprovalResolved { approval } => approval.thread_id == tid,
        DaemonEvent::PendingUpdated { thread_id, .. } => thread_id == tid,
        DaemonEvent::AsideUpdated { aside } => aside.thread_id == tid,
        DaemonEvent::HandoffCreated { handoff } => handoff.thread_id == tid,
        DaemonEvent::StatusText { thread_id, .. } => thread_id == tid,
        DaemonEvent::TerminalData { .. }
        | DaemonEvent::TerminalExit { .. }
        | DaemonEvent::QuotaUpdated { .. }
        | DaemonEvent::SymbolicUpdated { .. }
        | DaemonEvent::FileOverlapDetected { .. }
        | DaemonEvent::PluginUpdated { .. } => true,
    }
}

async fn write_msg<W: AsyncWrite + Unpin>(
    writer: &Arc<Mutex<W>>,
    msg: &ServerMessage,
) -> Result<()> {
    let mut line = serde_json::to_string(msg)?;
    line.push('\n');
    let mut w = writer.lock().await;
    w.write_all(line.as_bytes()).await?;
    w.flush().await?;
    Ok(())
}
