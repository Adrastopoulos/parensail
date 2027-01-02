use anyhow::Result;
use tokio::sync::mpsc;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{
    BranchGuardStatus, ClientRequest, CommitSummary, DiffResult, DiffScope, FileContent,
    GitStatusSnapshot, PluginInfo, PrInfo, Project, QuotaHealth, SymbolicSnapshot, Thread,
    ThreadSnapshot, WorktreeInfo,
};

use super::bridge_commands::{BridgeUpdate, UiCommand, WorkspacePayload};
use super::bridge_ext_handlers::handle_vcs_and_ext_command;

pub(crate) async fn refresh_all(client: &DaemonClient, tx: &mpsc::UnboundedSender<BridgeUpdate>) {
    let projects: Vec<Project> = client
        .call(ClientRequest::ListProjects)
        .await
        .unwrap_or_default();
    let threads: Vec<Thread> = client
        .call(ClientRequest::ListThreads)
        .await
        .unwrap_or_default();
    let first_id = threads.first().map(|t| t.id.clone());
    let _ = tx.send(BridgeUpdate::Lists { projects, threads });

    if let Ok(sym) = client
        .call::<SymbolicSnapshot>(ClientRequest::SymbolicSnapshot)
        .await
    {
        let _ = tx.send(BridgeUpdate::SymbolicLoaded(Box::new(sym)));
    }
    if let Ok(plugins) = client
        .call::<Vec<PluginInfo>>(ClientRequest::PluginList)
        .await
    {
        let _ = tx.send(BridgeUpdate::PluginsLoaded(plugins));
    }
    if let Ok(quotas) = client
        .call::<Vec<QuotaHealth>>(ClientRequest::QuotaStatus)
        .await
    {
        let _ = tx.send(BridgeUpdate::QuotasLoaded(quotas));
    }
    if let Some(tid) = first_id {
        let _ = load_thread(client, tx, &tid, false).await;
        let _ = load_workspace(client, tx, &tid, DiffScope::Uncommitted).await;
    }
}

pub(crate) async fn load_thread(
    client: &DaemonClient,
    tx: &mpsc::UnboundedSender<BridgeUpdate>,
    thread_id: &str,
    secondary: bool,
) -> Result<()> {
    let snap: ThreadSnapshot = client
        .call(ClientRequest::GetThread {
            thread_id: thread_id.to_string(),
        })
        .await?;
    if secondary {
        let _ = tx.send(BridgeUpdate::SecondarySnapshot(Box::new(snap)));
    } else {
        let _ = tx.send(BridgeUpdate::Snapshot(Box::new(snap)));
    }
    Ok(())
}

pub(crate) async fn load_workspace(
    client: &DaemonClient,
    tx: &mpsc::UnboundedSender<BridgeUpdate>,
    thread_id: &str,
    scope: DiffScope,
) -> Result<()> {
    let files: Vec<String> = client
        .call(ClientRequest::ListFiles {
            thread_id: thread_id.to_string(),
        })
        .await
        .unwrap_or_default();
    let git_status: GitStatusSnapshot = client
        .call(ClientRequest::GitStatus {
            thread_id: thread_id.to_string(),
        })
        .await?;
    let diff: DiffResult = client
        .call(ClientRequest::GitDiff {
            thread_id: thread_id.to_string(),
            path: None,
            scope: Some(scope),
        })
        .await?;
    let commits: Vec<CommitSummary> = client
        .call(ClientRequest::GitLog {
            thread_id: thread_id.to_string(),
            limit: 15,
        })
        .await
        .unwrap_or_default();
    let branch_guard: BranchGuardStatus = client
        .call(ClientRequest::BranchGuardCheck {
            thread_id: thread_id.to_string(),
        })
        .await
        .unwrap_or(BranchGuardStatus {
            branch: None,
            is_protected: false,
            reason: None,
            suggested_worktree_branch: None,
        });
    let worktrees: Vec<WorktreeInfo> = client
        .call(ClientRequest::ListWorktrees {
            thread_id: thread_id.to_string(),
        })
        .await
        .unwrap_or_default();
    let pr: Option<PrInfo> = client
        .call(ClientRequest::GitPrStatus {
            thread_id: thread_id.to_string(),
        })
        .await
        .unwrap_or(None);

    let _ = tx.send(BridgeUpdate::Workspace(Box::new(WorkspacePayload {
        thread_id: thread_id.to_string(),
        files,
        git_status,
        diff,
        commits,
        branch_guard,
        worktrees,
        pr,
    })));
    Ok(())
}

pub(crate) async fn handle_command(
    client: &DaemonClient,
    tx: &mpsc::UnboundedSender<BridgeUpdate>,
    cmd: UiCommand,
) -> Result<()> {
    match cmd {
        UiCommand::SelectThread(tid) => {
            load_thread(client, tx, &tid, false).await?;
            load_workspace(client, tx, &tid, DiffScope::Uncommitted).await?;
        }
        UiCommand::SelectSecondaryThread(tid) => {
            load_thread(client, tx, &tid, true).await?;
        }
        UiCommand::CreateThread {
            root_path,
            harness,
            create_worktree,
            branch_name,
        } => {
            let thread: Thread = client
                .call(ClientRequest::CreateThread {
                    root_path,
                    title: None,
                    harness: Some(harness),
                    model: None,
                    effort: None,
                    mode: None,
                    create_worktree,
                    branch_name,
                })
                .await?;
            refresh_all(client, tx).await;
            load_thread(client, tx, &thread.id, false).await?;
            load_workspace(client, tx, &thread.id, DiffScope::Uncommitted).await?;
        }
        UiCommand::SwitchHarness { thread_id, harness } => {
            client
                .call_raw(ClientRequest::SwitchHarness {
                    thread_id: thread_id.clone(),
                    harness,
                    model: None,
                    effort: None,
                })
                .await?;
            load_thread(client, tx, &thread_id, false).await?;
        }
        UiCommand::SetMode { thread_id, mode } => {
            client
                .call_raw(ClientRequest::UpdateThread {
                    thread_id: thread_id.clone(),
                    title: None,
                    model: None,
                    effort: None,
                    mode: Some(mode),
                })
                .await?;
            load_thread(client, tx, &thread_id, false).await?;
        }
        UiCommand::SendMessage {
            thread_id,
            text,
            action,
        } => {
            client
                .call_raw(ClientRequest::SendMessage {
                    thread_id,
                    text,
                    action,
                })
                .await?;
        }
        UiCommand::CancelPending {
            thread_id,
            pending_id,
        } => {
            client
                .call_raw(ClientRequest::CancelPending {
                    thread_id,
                    pending_id,
                })
                .await?;
        }
        UiCommand::StopTurn(thread_id) => {
            client
                .call_raw(ClientRequest::StopTurn { thread_id })
                .await?;
        }
        UiCommand::AskAside {
            thread_id,
            question,
        } => {
            client
                .call_raw(ClientRequest::AskAside {
                    thread_id,
                    question,
                    harness: None,
                    model: None,
                })
                .await?;
        }
        UiCommand::ResolveApproval {
            thread_id,
            approval_id,
            allow,
        } => {
            client
                .call_raw(ClientRequest::ResolveApproval {
                    thread_id,
                    approval_id,
                    allow,
                })
                .await?;
        }
        UiCommand::RefreshWorkspace { thread_id, scope } => {
            load_workspace(client, tx, &thread_id, scope).await?;
        }
        UiCommand::ReadFile { thread_id, path } => {
            let file: FileContent = client
                .call(ClientRequest::ReadFile { thread_id, path })
                .await?;
            let _ = tx.send(BridgeUpdate::FileLoaded(file));
        }
        UiCommand::WriteFile {
            thread_id,
            path,
            content,
        } => {
            client
                .call_raw(ClientRequest::WriteFile {
                    thread_id: thread_id.clone(),
                    path: path.clone(),
                    content,
                })
                .await?;
            let _ = tx.send(BridgeUpdate::FileSaved(path));
            load_workspace(client, tx, &thread_id, DiffScope::Uncommitted).await?;
        }
        other => handle_vcs_and_ext_command(client, tx, other).await?,
    }
    Ok(())
}
