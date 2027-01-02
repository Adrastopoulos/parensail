use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::time::Duration;

use anyhow::{Result, anyhow};
use tokio::sync::broadcast;
use trimarun_daemon::client::DaemonClient;
use trimarun_daemon::config::TrimarunConfig;
use trimarun_daemon::orchestrator::Orchestrator;
use trimarun_daemon::server::DaemonServer;
use trimarun_daemon::storage::Store;
use trimarun_daemon::terminal::TerminalManager;
use trimarun_protocol::ClientRequest;

pub async fn connect_or_start(cfg: &TrimarunConfig, tcp: Option<&str>) -> Result<DaemonClient> {
    if let Some(addr) = tcp {
        return DaemonClient::connect_tcp(addr).await;
    }
    let socket = cfg.socket_path();
    if let Ok(client) = DaemonClient::connect_unix(&socket).await
        && client.call_raw(ClientRequest::Ping).await.is_ok()
    {
        return Ok(client);
    }

    spawn_detached_daemon(&socket)?;

    for _ in 0..50 {
        tokio::time::sleep(Duration::from_millis(60)).await;
        if let Ok(client) = DaemonClient::connect_unix(&socket).await
            && client.call_raw(ClientRequest::Ping).await.is_ok()
        {
            return Ok(client);
        }
    }
    Err(anyhow!(
        "trimarund did not start listening on {} in time",
        socket.display()
    ))
}

pub async fn run_daemon_foreground(
    mut cfg: TrimarunConfig,
    mobile: bool,
    mobile_port: Option<u16>,
    mobile_bind: Option<String>,
) -> Result<()> {
    if mobile || mobile_port.is_some() || mobile_bind.is_some() {
        cfg.mobile.enabled = true;
    }
    if let Some(p) = mobile_port {
        cfg.mobile.port = p;
    }
    if let Some(b) = mobile_bind {
        cfg.mobile.bind_addr = Some(b);
    }
    let store = Store::open(&cfg.db_path())?;
    store.recover_on_startup()?;
    let (events_tx, _) = broadcast::channel(1024);
    let terminals = TerminalManager::new(events_tx.clone());
    let orch = Orchestrator::new(cfg.clone(), store, events_tx);
    let server = DaemonServer::new(orch, terminals.clone());
    let _ = server.start_mcp_server().await;
    server.maybe_start_mobile().await?;
    let socket = cfg.socket_path();
    tokio::select! {
        res = server.run_unix(&socket) => res?,
        _ = tokio::signal::ctrl_c() => {}
    }
    server.mobile.stop().await;
    terminals.kill_all();
    let _ = std::fs::remove_file(&socket);
    Ok(())
}

fn find_sibling_bin(name: &str) -> Option<PathBuf> {
    if let Ok(exe) = std::env::current_exe()
        && let Some(dir) = exe.parent()
    {
        let sibling = dir.join(name);
        if sibling.is_file() {
            return Some(sibling);
        }
    }
    trimarun_daemon::config::find_executable(name, None)
}

fn spawn_detached_daemon(socket: &Path) -> Result<()> {
    if let Some(parent) = socket.parent() {
        std::fs::create_dir_all(parent)?;
    }
    let daemon_bin = find_sibling_bin("trimarund").ok_or_else(|| {
        anyhow!("cannot locate `trimarund` binary; build the workspace or add it to PATH")
    })?;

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
    Ok(())
}

pub fn launch_desktop_app(socket: &Path) -> Result<()> {
    let desktop_bin = find_sibling_bin("trimarun-desktop").ok_or_else(|| {
        anyhow!("cannot locate `trimarun-desktop`; run `cargo build -p trimarun-desktop` or use `trimarun tui`")
    })?;
    let mut cmd = std::process::Command::new(desktop_bin);
    cmd.env("TRIMARUN_SOCKET", socket)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());
    cmd.spawn()?;
    Ok(())
}
