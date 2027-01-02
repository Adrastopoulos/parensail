use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::time::Duration;

use anyhow::{Result, anyhow};
use tokio::sync::mpsc;
use trimarun_daemon::client::DaemonClient;
use trimarun_daemon::config::TrimarunConfig;
use trimarun_protocol::{ClientRequest, DaemonStatus};

use super::bridge_commands::{BridgeUpdate, UiCommand};
use super::bridge_handlers::{handle_command, refresh_all};

pub struct DaemonBridge {
    pub cmd_tx: mpsc::UnboundedSender<UiCommand>,
    pub update_rx: std::sync::Mutex<mpsc::UnboundedReceiver<BridgeUpdate>>,
}

impl DaemonBridge {
    pub fn spawn(socket_override: Option<PathBuf>) -> Self {
        let (cmd_tx, mut cmd_rx) = mpsc::unbounded_channel::<UiCommand>();
        let (upd_tx, upd_rx) = mpsc::unbounded_channel::<BridgeUpdate>();

        std::thread::spawn(move || {
            let rt = tokio::runtime::Builder::new_multi_thread()
                .enable_all()
                .worker_threads(2)
                .build()
                .expect("tokio runtime");

            rt.block_on(async move {
                let cfg = match TrimarunConfig::load(None) {
                    Ok(c) => c,
                    Err(e) => {
                        let _ = upd_tx.send(BridgeUpdate::Error(e.to_string()));
                        return;
                    }
                };
                let socket_path = socket_override.unwrap_or_else(|| cfg.socket_path());
                let client = match connect_or_spawn(&socket_path).await {
                    Ok(c) => c,
                    Err(e) => {
                        let _ = upd_tx.send(BridgeUpdate::Error(e.to_string()));
                        return;
                    }
                };

                let _ = client
                    .call_raw(ClientRequest::Subscribe { thread_id: None })
                    .await;

                if let Ok(status) = client.call::<DaemonStatus>(ClientRequest::Status).await {
                    let _ = upd_tx.send(BridgeUpdate::Connected(Box::new(status)));
                }

                let mut ev_rx = client.subscribe_events();
                let ev_tx = upd_tx.clone();
                tokio::spawn(async move {
                    while let Ok(ev) = ev_rx.recv().await {
                        if ev_tx.send(BridgeUpdate::Event(Box::new(ev))).is_err() {
                            break;
                        }
                    }
                });

                refresh_all(&client, &upd_tx).await;

                while let Some(cmd) = cmd_rx.recv().await {
                    if let Err(err) = handle_command(&client, &upd_tx, cmd).await {
                        let _ = upd_tx.send(BridgeUpdate::Error(err.to_string()));
                    }
                }
            });
        });

        Self {
            cmd_tx,
            update_rx: std::sync::Mutex::new(upd_rx),
        }
    }

    pub fn send(&self, cmd: UiCommand) {
        let _ = self.cmd_tx.send(cmd);
    }
}

async fn connect_or_spawn(socket: &Path) -> Result<DaemonClient> {
    if let Ok(c) = DaemonClient::connect_unix(socket).await
        && c.call_raw(ClientRequest::Ping).await.is_ok()
    {
        return Ok(c);
    }
    let daemon_bin = std::env::current_exe()
        .ok()
        .and_then(|p| p.parent().map(|d| d.join("trimarund")))
        .filter(|p| p.is_file())
        .or_else(|| trimarun_daemon::config::find_executable("trimarund", None))
        .ok_or_else(|| anyhow!("cannot locate `trimarund` binary"))?;

    let mut cmd = std::process::Command::new(daemon_bin);
    cmd.stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        unsafe {
            cmd.pre_exec(|| {
                libc::setsid();
                Ok(())
            });
        }
    }
    cmd.spawn()?;
    for _ in 0..50 {
        tokio::time::sleep(Duration::from_millis(60)).await;
        if let Ok(c) = DaemonClient::connect_unix(socket).await
            && c.call_raw(ClientRequest::Ping).await.is_ok()
        {
            return Ok(c);
        }
    }
    Err(anyhow!("timed out connecting to trimarund"))
}
