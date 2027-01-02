use anyhow::Result;
use tokio::sync::broadcast;
use tracing_subscriber::EnvFilter;
use trimarun_daemon::{
    config::TrimarunConfig, orchestrator::Orchestrator, server::DaemonServer, storage::Store,
    terminal::TerminalManager,
};

#[tokio::main]
async fn main() -> Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(
            EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("info")),
        )
        .with_writer(std::io::stderr)
        .init();

    let mut cfg = TrimarunConfig::load(None)?;

    let mut args = std::env::args().skip(1);
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--mobile" => cfg.mobile.enabled = true,
            "--mobile-port" => {
                if let Some(p) = args.next()
                    && let Ok(port) = p.parse::<u16>()
                {
                    cfg.mobile.port = port;
                    cfg.mobile.enabled = true;
                }
            }
            "--mobile-bind" => {
                if let Some(b) = args.next() {
                    cfg.mobile.bind_addr = Some(b);
                    cfg.mobile.enabled = true;
                }
            }
            _ => {}
        }
    }

    let store = Store::open(&cfg.db_path())?;
    store.recover_on_startup()?;

    let (events_tx, _) = broadcast::channel(1024);
    let terminals = TerminalManager::new(events_tx.clone());
    let orch = Orchestrator::new(cfg.clone(), store, events_tx);
    let server = DaemonServer::new(orch, terminals.clone());
    let _ = server.start_mcp_server().await;
    server.maybe_start_mobile().await?;

    let socket_path = cfg.socket_path();
    let tcp_addr = cfg.tcp_addr.clone();

    if let Some(addr) = tcp_addr {
        let s2 = server.clone();
        tokio::spawn(async move {
            if let Err(err) = s2.run_tcp(&addr).await {
                tracing::error!("TCP server failed: {err:#}");
            }
        });
    }

    tokio::select! {
        res = server.run_unix(&socket_path) => {
            res?;
        }
        _ = tokio::signal::ctrl_c() => {
            tracing::info!("trimarund shutting down");
        }
    }

    server.mobile.stop().await;
    terminals.kill_all();
    let _ = std::fs::remove_file(&socket_path);
    Ok(())
}
