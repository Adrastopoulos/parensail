use anyhow::{Result, anyhow};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, SymbolicEvalResult};

pub async fn run(
    client: &DaemonClient,
    code: Option<String>,
    stage: bool,
    exercise: Option<String>,
    commit: bool,
    rollback: bool,
) -> Result<()> {
    if commit {
        let res = client.call_raw(ClientRequest::SymbolicCommit).await?;
        println!("Committed symbolic generation {}", res["generation"]);
        return Ok(());
    }
    if rollback {
        let res = client.call_raw(ClientRequest::SymbolicRollback).await?;
        println!("Rolled back to symbolic generation {}", res["generation"]);
        return Ok(());
    }
    let expr =
        code.ok_or_else(|| anyhow!("provide a Scheme expression, --commit, or --rollback"))?;
    let res: SymbolicEvalResult = client
        .call(ClientRequest::SymbolicEval {
            code: expr,
            stage_only: stage,
            exercise,
        })
        .await?;
    if !res.stdout.is_empty() {
        println!("{}", res.stdout);
    }
    println!(
        "{} (gen {}{})",
        res.value,
        res.generation,
        if res.staged { ", staged" } else { "" }
    );
    Ok(())
}

pub async fn run_command(client: &DaemonClient, name: String, arg: String) -> Result<()> {
    let res = client
        .call_raw(ClientRequest::SymbolicRunCommand { name, arg })
        .await?;
    println!("{}", res["output"].as_str().unwrap_or(""));
    Ok(())
}
