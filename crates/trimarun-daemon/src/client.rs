use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;
use std::time::Duration;

use anyhow::{Result, anyhow};
use serde::de::DeserializeOwned;
use serde_json::Value;
use tokio::io::{AsyncBufReadExt, AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::net::{TcpStream, UnixStream};
use tokio::sync::{Mutex, broadcast, oneshot};
use trimarun_protocol::{ClientRequest, DaemonEvent, RpcRequestEnvelope, ServerMessage};
use uuid::Uuid;

#[derive(Clone)]
pub struct DaemonClient {
    tx: tokio::sync::mpsc::UnboundedSender<String>,
    pending: Arc<Mutex<HashMap<String, oneshot::Sender<Result<Value>>>>>,
    events: broadcast::Sender<DaemonEvent>,
}

impl DaemonClient {
    pub async fn connect_unix(socket_path: &Path) -> Result<Self> {
        let stream = UnixStream::connect(socket_path).await?;
        Ok(Self::from_stream(stream))
    }

    pub async fn connect_tcp(addr: &str) -> Result<Self> {
        let stream = TcpStream::connect(addr).await?;
        Ok(Self::from_stream(stream))
    }

    fn from_stream<S>(stream: S) -> Self
    where
        S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        let (reader, mut writer) = tokio::io::split(stream);
        let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel::<String>();
        let pending: Arc<Mutex<HashMap<String, oneshot::Sender<Result<Value>>>>> =
            Arc::new(Mutex::new(HashMap::new()));
        let (events, _) = broadcast::channel(512);

        tokio::spawn(async move {
            while let Some(line) = rx.recv().await {
                if writer.write_all(line.as_bytes()).await.is_err() {
                    break;
                }
                if writer.flush().await.is_err() {
                    break;
                }
            }
        });

        let pending_read = pending.clone();
        let events_read = events.clone();
        tokio::spawn(async move {
            let mut lines = BufReader::new(reader).lines();
            while let Ok(Some(line)) = lines.next_line().await {
                if line.trim().is_empty() {
                    continue;
                }
                let Ok(msg) = serde_json::from_str::<ServerMessage>(&line) else {
                    continue;
                };
                match msg {
                    ServerMessage::Response {
                        id,
                        ok,
                        result,
                        error,
                    } => {
                        if let Some(ch) = pending_read.lock().await.remove(&id) {
                            let res = if ok {
                                Ok(result.unwrap_or(Value::Null))
                            } else {
                                Err(anyhow!(error.unwrap_or_else(|| "RPC error".to_string())))
                            };
                            let _ = ch.send(res);
                        }
                    }
                    ServerMessage::Event { event } => {
                        let _ = events_read.send(event);
                    }
                }
            }
            let mut map = pending_read.lock().await;
            for (_, ch) in map.drain() {
                let _ = ch.send(Err(anyhow!("daemon connection closed")));
            }
        });

        Self {
            tx,
            pending,
            events,
        }
    }

    pub fn subscribe_events(&self) -> broadcast::Receiver<DaemonEvent> {
        self.events.subscribe()
    }

    pub async fn call_raw(&self, request: ClientRequest) -> Result<Value> {
        let id = Uuid::new_v4().to_string();
        let env = RpcRequestEnvelope {
            id: id.clone(),
            request,
        };
        let mut line = serde_json::to_string(&env)?;
        line.push('\n');

        let (resp_tx, resp_rx) = oneshot::channel();
        self.pending.lock().await.insert(id.clone(), resp_tx);
        self.tx
            .send(line)
            .map_err(|_| anyhow!("daemon connection closed"))?;

        tokio::time::timeout(Duration::from_secs(30), resp_rx)
            .await
            .map_err(|_| anyhow!("daemon request timed out"))??
    }

    pub async fn call<T: DeserializeOwned>(&self, request: ClientRequest) -> Result<T> {
        let val = self.call_raw(request).await?;
        Ok(serde_json::from_value(val)?)
    }
}
