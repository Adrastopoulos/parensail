use anyhow::{Result, anyhow};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, EffortLevel, HarnessId, PermissionMode, Thread};

#[allow(clippy::too_many_arguments)]
pub async fn run(
    client: &DaemonClient,
    path: String,
    harness: Option<String>,
    model: Option<String>,
    effort: Option<String>,
    mode: Option<String>,
    worktree: bool,
    branch: Option<String>,
) -> Result<()> {
    let h = harness
        .as_deref()
        .map(|s| HarnessId::parse(s).ok_or_else(|| anyhow!("unknown harness: {s}")))
        .transpose()?;
    let eff = effort
        .as_deref()
        .map(|s| EffortLevel::parse(s).ok_or_else(|| anyhow!("unknown effort: {s}")))
        .transpose()?;
    let pm = mode
        .as_deref()
        .map(|s| PermissionMode::parse(s).ok_or_else(|| anyhow!("unknown mode: {s}")))
        .transpose()?;

    let thread: Thread = client
        .call(ClientRequest::CreateThread {
            root_path: path,
            title: None,
            harness: h,
            model,
            effort: eff,
            mode: pm,
            create_worktree: worktree || branch.is_some(),
            branch_name: branch,
        })
        .await?;
    println!("{}", thread.id);
    Ok(())
}
