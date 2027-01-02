use anyhow::{Result, anyhow};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, HarnessId};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    harness: String,
    model: Option<String>,
) -> Result<()> {
    let h = HarnessId::parse(&harness).ok_or_else(|| anyhow!("unknown harness: {harness}"))?;
    let res = client
        .call_raw(ClientRequest::SwitchHarness {
            thread_id,
            harness: h,
            model,
            effort: None,
        })
        .await?;
    println!(
        "Switched thread to {} ({})",
        h.title(),
        res["thread"]["model"]
    );
    Ok(())
}
