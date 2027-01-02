use std::path::Path;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_protocol::{
    ClientRequest, DaemonEvent, DaemonStatus, DiffScope, format_review_comments_prompt,
};

use super::DaemonServer;
use crate::harnesses::detect_harnesses;
use crate::vcs::{self, AttributionMeta};

impl DaemonServer {
    pub async fn dispatch_core(&self, request: ClientRequest) -> Result<Value> {
        match request {
            ClientRequest::Ping => Ok(json!({ "pong": true })),
            ClientRequest::Status => {
                let harnesses = detect_harnesses(&self.orch.config).await;
                let projects = self.orch.store.list_projects()?;
                let threads = self.orch.store.list_threads()?;
                let (mobile_enabled, mobile_origin) = self.mobile.status_summary().await;
                let sym_gen = self
                    .orch
                    .symbolic
                    .snapshot()
                    .map(|s| s.generation)
                    .unwrap_or(0);
                Ok(serde_json::to_value(DaemonStatus {
                    version: env!("CARGO_PKG_VERSION").to_string(),
                    pid: std::process::id(),
                    socket_path: self
                        .orch
                        .config
                        .socket_path()
                        .to_string_lossy()
                        .into_owned(),
                    harnesses,
                    project_count: projects.len(),
                    thread_count: threads.len(),
                    active_turns: self.orch.active_turn_count(),
                    mobile_enabled,
                    mobile_origin,
                    mcp_url: self.orch.mcp_url(),
                    symbolic_generation: sym_gen,
                    plugin_count: self.orch.plugins.list().len(),
                    quotas: self.orch.quotas.snapshot(),
                })?)
            }
            ClientRequest::ListProjects => {
                Ok(serde_json::to_value(self.orch.store.list_projects()?)?)
            }
            ClientRequest::ListThreads => {
                Ok(serde_json::to_value(self.orch.store.list_threads()?)?)
            }
            ClientRequest::GetThread { thread_id } => {
                let snap = self
                    .orch
                    .store
                    .thread_snapshot(&thread_id)?
                    .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
                Ok(serde_json::to_value(snap)?)
            }
            ClientRequest::CreateThread {
                root_path,
                title,
                harness,
                model,
                effort,
                mode,
                create_worktree,
                branch_name,
            } => {
                let thread = self
                    .orch
                    .create_thread(
                        &root_path,
                        title,
                        harness,
                        model,
                        effort,
                        mode,
                        create_worktree,
                        branch_name,
                    )
                    .await?;
                Ok(serde_json::to_value(thread)?)
            }
            ClientRequest::DeleteThread { thread_id } => {
                let _ = self.orch.stop_turn(&thread_id);
                let _ = self.orch.symbolic.replace_thread_files(&thread_id, vec![]);
                self.orch.store.delete_thread(&thread_id)?;
                let _ = self.events.send(DaemonEvent::ThreadDeleted { thread_id });
                Ok(json!({ "deleted": true }))
            }
            ClientRequest::UpdateThread {
                thread_id,
                title,
                model,
                effort,
                mode,
            } => {
                let thread = self
                    .orch
                    .update_thread(&thread_id, title, model, effort, mode)?;
                Ok(serde_json::to_value(thread)?)
            }
            ClientRequest::SwitchHarness {
                thread_id,
                harness,
                model,
                effort,
            } => {
                let (thread, preview) = self
                    .orch
                    .switch_harness(&thread_id, harness, model, effort)
                    .await?;
                Ok(json!({ "thread": thread, "handoff_preview": preview }))
            }
            ClientRequest::SendMessage {
                thread_id,
                text,
                action,
            } => {
                let pending = self.orch.send_message(&thread_id, text, action).await?;
                Ok(json!({ "pending": pending }))
            }
            ClientRequest::CancelPending {
                thread_id,
                pending_id,
            } => {
                self.orch.cancel_pending(&thread_id, &pending_id)?;
                Ok(json!({ "cancelled": true }))
            }
            ClientRequest::StopTurn { thread_id } => {
                let stopped = self.orch.stop_turn(&thread_id)?;
                Ok(json!({ "stopped": stopped }))
            }
            ClientRequest::AskAside {
                thread_id,
                question,
                harness,
                model,
            } => {
                let aside = self
                    .orch
                    .ask_aside(&thread_id, question, harness, model)
                    .await?;
                Ok(serde_json::to_value(aside)?)
            }
            ClientRequest::ResolveApproval {
                thread_id,
                approval_id,
                allow,
            } => {
                let approval = self
                    .orch
                    .resolve_approval(&thread_id, &approval_id, allow)?;
                Ok(serde_json::to_value(approval)?)
            }
            ClientRequest::HandoffPreview {
                thread_id,
                target_harness,
            } => {
                let preview = self
                    .orch
                    .handoff_preview(&thread_id, target_harness)
                    .await?;
                Ok(serde_json::to_value(preview)?)
            }
            ClientRequest::ListFiles { thread_id } => {
                let cwd = self.thread_cwd(&thread_id)?;
                let files = crate::fs::list_workspace_files(Path::new(&cwd), 4000).await?;
                Ok(serde_json::to_value(files)?)
            }
            ClientRequest::ReadFile { thread_id, path } => {
                let cwd = self.thread_cwd(&thread_id)?;
                let file = crate::fs::read_workspace_file(Path::new(&cwd), &path, None, None)?;
                Ok(serde_json::to_value(file)?)
            }
            ClientRequest::WriteFile {
                thread_id,
                path,
                content,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                let (rel, bytes) =
                    crate::fs::write_workspace_file(Path::new(&cwd), &path, &content)?;
                Ok(json!({ "path": rel, "bytes": bytes }))
            }
            ClientRequest::GitStatus { thread_id } => {
                let cwd = self.thread_cwd(&thread_id)?;
                Ok(serde_json::to_value(
                    vcs::git_status(Path::new(&cwd)).await?,
                )?)
            }
            ClientRequest::GitDiff {
                thread_id,
                path,
                scope,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                let resolved_scope = scope.unwrap_or(DiffScope::Uncommitted);
                let latest_override = if resolved_scope == DiffScope::LatestTurn {
                    self.orch.store.get_turn_diff(&thread_id)?
                } else {
                    None
                };
                Ok(serde_json::to_value(
                    vcs::git_diff_scoped(
                        Path::new(&cwd),
                        path.as_deref(),
                        resolved_scope,
                        latest_override,
                    )
                    .await?,
                )?)
            }
            ClientRequest::GitLog { thread_id, limit } => {
                let cwd = self.thread_cwd(&thread_id)?;
                Ok(serde_json::to_value(
                    vcs::git_log(Path::new(&cwd), limit).await?,
                )?)
            }
            ClientRequest::BranchGuardCheck { thread_id } => {
                let cwd = self.thread_cwd(&thread_id)?;
                Ok(serde_json::to_value(
                    vcs::check_protected_branch(Path::new(&cwd)).await,
                )?)
            }
            ClientRequest::GitStage {
                thread_id,
                paths,
                patch,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                if let Some(p) = patch {
                    vcs::apply_patch(Path::new(&cwd), &p, true, false).await?;
                } else {
                    vcs::stage_files(Path::new(&cwd), paths.as_deref()).await?;
                }
                Ok(json!({ "ok": true }))
            }
            ClientRequest::GitUnstage {
                thread_id,
                paths,
                patch,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                if let Some(p) = patch {
                    vcs::apply_patch(Path::new(&cwd), &p, true, true).await?;
                } else {
                    vcs::unstage_files(Path::new(&cwd), paths.as_deref()).await?;
                }
                Ok(json!({ "ok": true }))
            }
            ClientRequest::GitRevert {
                thread_id,
                path,
                staged,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                vcs::revert_file(Path::new(&cwd), &path, staged).await?;
                Ok(json!({ "ok": true }))
            }
            ClientRequest::GitCommit {
                thread_id,
                message,
                paths,
                attribution,
                allow_protected,
            } => {
                let thread = self
                    .orch
                    .store
                    .get_thread(&thread_id)?
                    .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
                let ctx = json!({ "thread_id": thread_id, "message": message }).to_string();
                let _ = self.orch.symbolic.run_hook("before-commit", &ctx);
                let attr = if attribution {
                    let sid = self
                        .orch
                        .store
                        .get_native_session(&thread_id, thread.harness)?
                        .map(|s| s.native_session_id);
                    Some(AttributionMeta {
                        harness: thread.harness,
                        model: thread.model.clone(),
                        effort: thread.effort,
                        session_id: sid,
                    })
                } else {
                    None
                };
                let res = vcs::commit_changes(
                    Path::new(&thread.cwd),
                    &message,
                    paths.as_deref(),
                    attr.as_ref(),
                    allow_protected,
                )
                .await?;
                Ok(serde_json::to_value(res)?)
            }
            ClientRequest::GitPrStatus { thread_id } => {
                let cwd = self.thread_cwd(&thread_id)?;
                Ok(serde_json::to_value(
                    vcs::git_pr_status(Path::new(&cwd)).await?,
                )?)
            }
            ClientRequest::GitCreatePr {
                thread_id,
                title,
                body,
                draft,
            } => {
                let cwd = self.thread_cwd(&thread_id)?;
                let pr =
                    vcs::git_create_pr(Path::new(&cwd), title.as_deref(), body.as_deref(), draft)
                        .await?;
                Ok(serde_json::to_value(pr)?)
            }
            ClientRequest::DispatchReviewComments {
                thread_id,
                comments,
                note,
                action,
            } => {
                if comments.is_empty() {
                    return Err(anyhow!("review comment batch cannot be empty"));
                }
                let prompt = format_review_comments_prompt(&comments, note.as_deref());
                let pending = self.orch.send_message(&thread_id, prompt, action).await?;
                Ok(json!({ "pending": pending, "count": comments.len() }))
            }
            other => self.dispatch_extended(other).await,
        }
    }
}
