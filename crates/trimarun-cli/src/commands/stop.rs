use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::ClientRequest;

pub async fn run(client: &DaemonClient, thread_id: String) -> Result<()> {
    let res = client
        .call_raw(ClientRequest::StopTurn { thread_id })
        .await?;
    println!("stopped: {}", res["stopped"]);
    Ok(())
}
