use std::path::Path;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_protocol::{ClientRequest, DaemonEvent};

use super::DaemonServer;
use crate::mcp::server::{call_mcp_tool, list_all_mcp_tools};
use crate::vcs;

impl DaemonServer {
    pub(crate) async fn dispatch_extended(&self, request: ClientRequest) -> Result<Value> {
        match request {
            ClientRequest::MobilePairing { .. } => Err(anyhow!("pairing management is local-only")),
            ClientRequest::ListWorktrees { thread_id } => {
                let cwd = self.thread_cwd(&thread_id)?;
                Ok(serde_json::to_value(
                    vcs::list_worktrees(Path::new(&cwd)).await?,
                )?)
            }
            ClientRequest::CreateWorktree {
                thread_id,
                branch_name,
                base_ref,
            } => {
                let mut thread = self
                    .orch
                    .store
                    .get_thread(&thread_id)?
                    .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
                let project = self
                    .orch
                    .store
                    .get_project(&thread.project_id)?
                    .ok_or_else(|| anyhow!("project not found"))?;
                let wt = vcs::create_worktree(
                    Path::new(&project.root_path),
                    &self.orch.config.worktrees_dir(),
                    &branch_name,
                    base_ref.as_deref(),
                )
                .await?;
                thread.cwd = wt.path.clone();
                thread.worktree_path = Some(wt.path.clone());
                thread.branch = wt.branch.clone();
                let saved = self.orch.store.save_thread(&thread)?;
                let _ = self
                    .events
                    .send(DaemonEvent::ThreadUpdated { thread: saved });
                Ok(serde_json::to_value(wt)?)
            }
            ClientRequest::RemoveWorktree {
                thread_id,
                worktree_path,
                force,
            } => {
                let thread = self
                    .orch
                    .store
                    .get_thread(&thread_id)?
                    .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
                let project = self
                    .orch
                    .store
                    .get_project(&thread.project_id)?
                    .ok_or_else(|| anyhow!("project not found"))?;
                vcs::remove_worktree(
                    Path::new(&project.root_path),
                    Path::new(&worktree_path),
                    force,
                )
                .await?;
                Ok(json!({ "removed": true }))
            }
            ClientRequest::TerminalCreate {
                thread_id,
                cwd,
                cols,
                rows,
            } => {
                let resolved_cwd = match cwd {
                    Some(c) => c,
                    None => match &thread_id {
                        Some(tid) => self.thread_cwd(tid)?,
                        None => std::env::current_dir()?.to_string_lossy().into_owned(),
                    },
                };
                let info = self.terminals.create(
                    thread_id,
                    &resolved_cwd,
                    cols.unwrap_or(100),
                    rows.unwrap_or(28),
                )?;
                Ok(serde_json::to_value(info)?)
            }
            ClientRequest::TerminalList { thread_id } => Ok(serde_json::to_value(
                self.terminals.list(thread_id.as_deref()),
            )?),
            ClientRequest::TerminalWrite { terminal_id, data } => {
                self.terminals.write(&terminal_id, &data)?;
                Ok(json!({ "ok": true }))
            }
            ClientRequest::TerminalResize {
                terminal_id,
                cols,
                rows,
            } => {
                self.terminals.resize(&terminal_id, cols, rows)?;
                Ok(json!({ "ok": true }))
            }
            ClientRequest::TerminalKill { terminal_id } => {
                self.terminals.kill(&terminal_id)?;
                Ok(json!({ "killed": true }))
            }
            ClientRequest::TerminalScrollback { terminal_id } => {
                let data = self.terminals.scrollback(&terminal_id)?;
                Ok(json!({ "data": data }))
            }
            ClientRequest::SymbolicSnapshot => {
                Ok(serde_json::to_value(self.orch.symbolic.snapshot()?)?)
            }
            ClientRequest::SymbolicEval {
                code,
                stage_only,
                exercise,
            } => {
                let res = self.orch.symbolic.eval(code, stage_only, exercise)?;
                if let Ok(snap) = self.orch.symbolic.snapshot() {
                    let _ = self
                        .events
                        .send(DaemonEvent::SymbolicUpdated { snapshot: snap });
                }
                Ok(serde_json::to_value(res)?)
            }
            ClientRequest::SymbolicCommit => {
                let generation = self.orch.symbolic.commit()?;
                if let Ok(snap) = self.orch.symbolic.snapshot() {
                    let _ = self
                        .events
                        .send(DaemonEvent::SymbolicUpdated { snapshot: snap });
                }
                Ok(json!({ "generation": generation }))
            }
            ClientRequest::SymbolicRollback => {
                let generation = self.orch.symbolic.rollback("manual rollback")?;
                if let Ok(snap) = self.orch.symbolic.snapshot() {
                    let _ = self
                        .events
                        .send(DaemonEvent::SymbolicUpdated { snapshot: snap });
                }
                Ok(json!({ "generation": generation }))
            }
            ClientRequest::SymbolicRunCommand { name, arg } => {
                let out = match self.orch.symbolic.run_command(&name, &arg) {
                    Ok(v) => v,
                    Err(_) => self.orch.plugins.run_command(&name, &arg)?,
                };
                Ok(json!({ "output": out }))
            }
            ClientRequest::FactsQuery { relation, pattern } => {
                let facts = self.orch.symbolic.query_facts(relation, pattern)?;
                Ok(serde_json::to_value(facts)?)
            }
            ClientRequest::FactsAssert { relation, args } => {
                let inserted = self
                    .orch
                    .symbolic
                    .assert_fact(relation.clone(), args.clone())?;
                self.orch.store.persist_fact(&relation, &args)?;
                if let Ok(snap) = self.orch.symbolic.snapshot() {
                    let _ = self
                        .events
                        .send(DaemonEvent::SymbolicUpdated { snapshot: snap });
                }
                Ok(json!({ "inserted": inserted }))
            }
            ClientRequest::FactsRetract { relation, args } => {
                let removed = self
                    .orch
                    .symbolic
                    .retract_fact(relation.clone(), args.clone())?;
                self.orch.store.delete_fact(&relation, &args)?;
                if let Ok(snap) = self.orch.symbolic.snapshot() {
                    let _ = self
                        .events
                        .send(DaemonEvent::SymbolicUpdated { snapshot: snap });
                }
                Ok(json!({ "removed": removed }))
            }
            ClientRequest::FactsOverlaps => {
                Ok(serde_json::to_value(self.orch.symbolic.file_overlaps()?)?)
            }
            ClientRequest::PluginList => Ok(serde_json::to_value(self.orch.plugins.list())?),
            ClientRequest::PluginInstall { source_dir } => {
                let info = self.orch.plugins.install(Path::new(&source_dir))?;
                let _ = self.orch.store.set_plugin_enabled(&info.name, true);
                let _ = self.events.send(DaemonEvent::PluginUpdated {
                    plugins: self.orch.plugins.list(),
                });
                Ok(serde_json::to_value(info)?)
            }
            ClientRequest::PluginReload { name } => {
                let list = self.orch.plugins.reload(name.as_deref())?;
                let _ = self.events.send(DaemonEvent::PluginUpdated {
                    plugins: list.clone(),
                });
                Ok(serde_json::to_value(list)?)
            }
            ClientRequest::PluginInspect { name } => {
                Ok(serde_json::to_value(self.orch.plugins.inspect(&name)?)?)
            }
            ClientRequest::PluginSetEnabled { name, enabled } => {
                let info = self.orch.plugins.set_enabled(&name, enabled)?;
                self.orch.store.set_plugin_enabled(&name, enabled)?;
                let _ = self.events.send(DaemonEvent::PluginUpdated {
                    plugins: self.orch.plugins.list(),
                });
                Ok(serde_json::to_value(info)?)
            }
            ClientRequest::QuotaStatus => Ok(serde_json::to_value(self.orch.quotas.snapshot())?),
            ClientRequest::McpToolsList => Ok(serde_json::to_value(list_all_mcp_tools(
                &self.orch.symbolic,
                &self.orch.plugins,
            ))?),
            ClientRequest::McpToolCall { name, arguments } => {
                let output =
                    call_mcp_tool(&name, &arguments, &self.orch.symbolic, &self.orch.plugins)?;
                Ok(json!({ "output": output }))
            }
            ClientRequest::Subscribe { .. } => Ok(json!({ "subscribed": true })),
            _ => Err(anyhow!("unhandled RPC request")),
        }
    }
}
