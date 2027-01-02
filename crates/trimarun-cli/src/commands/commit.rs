use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, CommitResult};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    message: String,
    attribution: bool,
    allow_protected: bool,
) -> Result<()> {
    let res: CommitResult = client
        .call(ClientRequest::GitCommit {
            thread_id,
            message,
            paths: None,
            attribution,
            allow_protected,
        })
        .await?;
    println!(
        "Committed {} on {}",
        res.sha,
        res.branch.as_deref().unwrap_or("HEAD")
    );
    Ok(())
}
