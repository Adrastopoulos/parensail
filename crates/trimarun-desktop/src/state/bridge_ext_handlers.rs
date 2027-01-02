use anyhow::Result;
use tokio::sync::mpsc;
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{
    ClientRequest, CommitResult, DiffScope, MobilePairingInfo, PluginInfo, PrInfo,
    SymbolicEvalResult, SymbolicSnapshot, TerminalInfo,
};

use super::bridge_commands::{BridgeUpdate, UiCommand};
use super::bridge_handlers::{load_thread, load_workspace};

pub(crate) async fn handle_vcs_and_ext_command(
    client: &DaemonClient,
    tx: &mpsc::UnboundedSender<BridgeUpdate>,
    cmd: UiCommand,
) -> Result<()> {
    match cmd {
        UiCommand::StageAll(tid) => {
            client
                .call_raw(ClientRequest::GitStage {
                    thread_id: tid.clone(),
                    paths: None,
                    patch: None,
                })
                .await?;
            load_workspace(client, tx, &tid, DiffScope::Uncommitted).await?;
        }
        UiCommand::UnstageAll(tid) => {
            client
                .call_raw(ClientRequest::GitUnstage {
                    thread_id: tid.clone(),
                    paths: None,
                    patch: None,
                })
                .await?;
            load_workspace(client, tx, &tid, DiffScope::Uncommitted).await?;
        }
        UiCommand::Commit {
            thread_id,
            message,
            attribution,
            allow_protected,
        } => {
            let res: CommitResult = client
                .call(ClientRequest::GitCommit {
                    thread_id: thread_id.clone(),
                    message,
                    paths: None,
                    attribution,
                    allow_protected,
                })
                .await?;
            let _ = tx.send(BridgeUpdate::Committed(res));
            load_workspace(client, tx, &thread_id, DiffScope::Uncommitted).await?;
        }
        UiCommand::CreatePr {
            thread_id,
            title,
            draft,
        } => {
            let pr: PrInfo = client
                .call(ClientRequest::GitCreatePr {
                    thread_id: thread_id.clone(),
                    title,
                    body: None,
                    draft,
                })
                .await?;
            let _ = tx.send(BridgeUpdate::PrLoaded {
                thread_id,
                pr: Some(pr),
            });
        }
        UiCommand::DispatchReviewComments {
            thread_id,
            comments,
            note,
            action,
        } => {
            client
                .call_raw(ClientRequest::DispatchReviewComments {
                    thread_id,
                    comments,
                    note,
                    action,
                })
                .await?;
        }
        UiCommand::RequestMobilePairing { enable, rotate } => {
            let info: MobilePairingInfo = client
                .call(ClientRequest::MobilePairing {
                    enable,
                    rotate,
                    port: None,
                    bind_addr: None,
                })
                .await?;
            let _ = tx.send(BridgeUpdate::MobilePairing(Box::new(info)));
        }
        UiCommand::CreateWorktree {
            thread_id,
            branch_name,
        } => {
            client
                .call_raw(ClientRequest::CreateWorktree {
                    thread_id: thread_id.clone(),
                    branch_name,
                    base_ref: None,
                })
                .await?;
            load_thread(client, tx, &thread_id, false).await?;
            load_workspace(client, tx, &thread_id, DiffScope::Uncommitted).await?;
        }
        UiCommand::TerminalEnsure(thread_id) => {
            let existing: Vec<TerminalInfo> = client
                .call(ClientRequest::TerminalList {
                    thread_id: Some(thread_id.clone()),
                })
                .await
                .unwrap_or_default();
            let info = if let Some(found) = existing.into_iter().find(|t| t.alive) {
                found
            } else {
                client
                    .call(ClientRequest::TerminalCreate {
                        thread_id: Some(thread_id),
                        cwd: None,
                        cols: Some(100),
                        rows: Some(26),
                    })
                    .await?
            };
            let sb = client
                .call_raw(ClientRequest::TerminalScrollback {
                    terminal_id: info.id.clone(),
                })
                .await?;
            let _ = tx.send(BridgeUpdate::TerminalReady {
                info,
                scrollback: sb["data"].as_str().unwrap_or("").to_string(),
            });
        }
        UiCommand::TerminalWrite { terminal_id, data } => {
            client
                .call_raw(ClientRequest::TerminalWrite { terminal_id, data })
                .await?;
        }
        UiCommand::SymbolicRefresh => {
            let sym: SymbolicSnapshot = client.call(ClientRequest::SymbolicSnapshot).await?;
            let _ = tx.send(BridgeUpdate::SymbolicLoaded(Box::new(sym)));
        }
        UiCommand::SymbolicEval {
            code,
            stage_only,
            exercise,
        } => {
            let res: SymbolicEvalResult = client
                .call(ClientRequest::SymbolicEval {
                    code,
                    stage_only,
                    exercise,
                })
                .await?;
            let _ = tx.send(BridgeUpdate::SymbolicEvalDone(res));
            let sym: SymbolicSnapshot = client.call(ClientRequest::SymbolicSnapshot).await?;
            let _ = tx.send(BridgeUpdate::SymbolicLoaded(Box::new(sym)));
        }
        UiCommand::SymbolicCommit => {
            client.call_raw(ClientRequest::SymbolicCommit).await?;
            let sym: SymbolicSnapshot = client.call(ClientRequest::SymbolicSnapshot).await?;
            let _ = tx.send(BridgeUpdate::SymbolicLoaded(Box::new(sym)));
        }
        UiCommand::SymbolicRollback => {
            client.call_raw(ClientRequest::SymbolicRollback).await?;
            let sym: SymbolicSnapshot = client.call(ClientRequest::SymbolicSnapshot).await?;
            let _ = tx.send(BridgeUpdate::SymbolicLoaded(Box::new(sym)));
        }
        UiCommand::SymbolicRunCommand { name, arg } => {
            let val = client
                .call_raw(ClientRequest::SymbolicRunCommand { name, arg })
                .await?;
            let _ = tx.send(BridgeUpdate::CommandOutput(
                val["output"].as_str().unwrap_or("ok").to_string(),
            ));
        }
        UiCommand::PluginRefresh => {
            let list: Vec<PluginInfo> = client.call(ClientRequest::PluginList).await?;
            let _ = tx.send(BridgeUpdate::PluginsLoaded(list));
        }
        UiCommand::PluginReload(name) => {
            let list: Vec<PluginInfo> = client.call(ClientRequest::PluginReload { name }).await?;
            let _ = tx.send(BridgeUpdate::PluginsLoaded(list));
        }
        UiCommand::PluginSetEnabled { name, enabled } => {
            client
                .call_raw(ClientRequest::PluginSetEnabled { name, enabled })
                .await?;
            let list: Vec<PluginInfo> = client.call(ClientRequest::PluginList).await?;
            let _ = tx.send(BridgeUpdate::PluginsLoaded(list));
        }
        _ => {}
    }
    Ok(())
}
