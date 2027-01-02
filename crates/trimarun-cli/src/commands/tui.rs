use anyhow::Result;
use trimarun_daemon::client::DaemonClient;

pub async fn run(client: &DaemonClient, path: Option<String>) -> Result<()> {
    crate::tui::run_tui(client.clone(), path).await
}
