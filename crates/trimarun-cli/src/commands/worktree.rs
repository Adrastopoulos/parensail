use anyhow::Result;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{ClientRequest, WorktreeInfo};

use crate::cli::WorktreeCmd;

pub async fn run(client: &DaemonClient, action: WorktreeCmd) -> Result<()> {
    match action {
        WorktreeCmd::List { thread_id } => {
            let list: Vec<WorktreeInfo> = client
                .call(ClientRequest::ListWorktrees { thread_id })
                .await?;
            for wt in list {
                println!(
                    "{}  [{}]  {}",
                    wt.path,
                    wt.branch.as_deref().unwrap_or("detached"),
                    &wt.head[..wt.head.len().min(8)]
                );
            }
        }
        WorktreeCmd::New { thread_id, branch } => {
            let wt: WorktreeInfo = client
                .call(ClientRequest::CreateWorktree {
                    thread_id,
                    branch_name: branch,
                    base_ref: None,
                })
                .await?;
            println!(
                "Created worktree at {} ({})",
                wt.path,
                wt.branch.unwrap_or_default()
            );
        }
        WorktreeCmd::Remove {
            thread_id,
            path,
            force,
        } => {
            client
                .call_raw(ClientRequest::RemoveWorktree {
                    thread_id,
                    worktree_path: path,
                    force,
                })
                .await?;
            println!("Removed worktree.");
        }
    }
    Ok(())
}
