use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_daemon::config::TrimarunConfig;

use crate::daemon_boot::launch_desktop_app;

pub async fn run(cfg: &TrimarunConfig, client: &DaemonClient) -> Result<()> {
    match launch_desktop_app(&cfg.socket_path()) {
        Ok(()) => Ok(()),
        Err(err) => {
            eprintln!("Desktop launcher unavailable ({err}); opening TUI...");
            crate::tui::run_tui(client.clone(), None).await
        }
    }
}
