use anyhow::{Result, anyhow};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, DiffResult, DiffScope};

pub async fn run(
    client: &DaemonClient,
    thread_id: String,
    path: Option<String>,
    scope_str: String,
) -> Result<()> {
    let scope = DiffScope::parse(&scope_str).ok_or_else(|| {
        anyhow!(
            "invalid diff scope `{scope_str}` (expected latest | uncommitted | commit:<sha> | base)"
        )
    })?;
    let diff: DiffResult = client
        .call(ClientRequest::GitDiff {
            thread_id,
            path,
            scope: Some(scope),
        })
        .await?;
    if !diff.staged_patch.is_empty() {
        println!("# Staged ({})\n{}", diff.scope.label(), diff.staged_patch);
    }
    if !diff.patch.is_empty() {
        println!("{}", diff.patch);
    }
    if diff.staged_patch.is_empty() && diff.patch.is_empty() {
        println!("No changes in scope `{}`.", diff.scope.label());
    }
    Ok(())
}
