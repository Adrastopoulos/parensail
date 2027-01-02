use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use anyhow::{Result, anyhow};
use tokio::sync::{mpsc, watch};
use trimarun_protocol::{
    DaemonEvent, MessageRole, MessageStatus, NativeSession, PendingKind, PendingStatus,
    ThreadStatus,
};
use uuid::Uuid;

use super::handoff_builder::build_handoff_packet;
use super::turn_sink::OrchestratorSink;
use super::{ActiveTurn, Orchestrator};
use crate::harnesses::{TurnRequest, agent_home_dir, resolve_harness_profile, scope_key};
use crate::storage::now_ms;
use crate::vcs;

impl Orchestrator {
    pub(crate) async fn execute_turn_loop(
        &self,
        thread_id: &str,
        initial_prompt: String,
    ) -> Result<()> {
        let mut next_prompt = Some(initial_prompt);
        while let Some(prompt) = next_prompt.take() {
            let interrupted = self.run_single_turn(thread_id, &prompt).await?;
            if interrupted {
                break;
            }
            let pending = self.store.list_pending_inputs(thread_id)?;
            if let Some(next_q) = pending
                .into_iter()
                .find(|p| p.kind == PendingKind::Queue && p.status == PendingStatus::Queued)
            {
                self.store.delete_pending_input(&next_q.id)?;
                self.broadcast_pending(thread_id)?;
                next_prompt = Some(next_q.text);
            }
        }
        Ok(())
    }

    async fn run_single_turn(&self, thread_id: &str, prompt: &str) -> Result<bool> {
        let mut thread = self
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
        let turn_id = Uuid::new_v4().to_string();

        // Fire symbolic & plugin `before-turn` hooks (faulty symbolic hook auto-rolls back safely).
        let hook_ctx = serde_json::json!({
            "thread_id": thread_id,
            "turn_id": turn_id,
            "harness": thread.harness.as_str(),
            "cwd": thread.cwd,
        })
        .to_string();
        if let Err(err) = self.symbolic.run_hook("before-turn", &hook_ctx) {
            tracing::warn!("symbolic before-turn hook fault handled safely: {err}");
            if let Ok(snap) = self.symbolic.snapshot() {
                self.emit(DaemonEvent::SymbolicUpdated { snapshot: snap });
            }
        }
        let _ = self.plugins.fire_hook("before-turn", &hook_ctx);

        let (exe, profile, _) = resolve_harness_profile(&self.config, thread.harness)?;
        let (effective_base_url, effective_key) = self
            .resolve_effective_base_url(thread.harness, &profile)
            .await?;
        let scope_base = profile.gateway.as_deref().or(effective_base_url.as_deref());
        let expected_scope = scope_key(Path::new(&thread.cwd), thread.harness, scope_base, &exe);
        let existing_session = self
            .store
            .get_native_session(thread_id, thread.harness)?
            .filter(|s| s.scope_key == expected_scope);

        let messages_before = self.store.list_messages(thread_id)?;
        let tools_before = self.store.list_tool_calls(thread_id)?;
        let prev_harness = messages_before.iter().rev().find_map(|m| m.harness);

        let handoff = build_handoff_packet(
            &thread,
            prev_harness,
            thread.harness,
            &messages_before,
            &tools_before,
            existing_session.as_ref(),
            false,
        )
        .await;

        if let Some(ref packet) = handoff {
            self.store.save_handoff(packet)?;
            self.emit(DaemonEvent::HandoffCreated {
                handoff: packet.clone(),
            });
            let notice = self.store.append_message(
                thread_id,
                MessageRole::Handoff,
                Some(thread.harness),
                &format!(
                    "Context handoff to {} ({} messages, branch: {})",
                    thread.harness.title(),
                    packet.message_count,
                    packet.git_branch.as_deref().unwrap_or("none")
                ),
                Some(&turn_id),
                MessageStatus::Complete,
            )?;
            self.emit(DaemonEvent::MessageCreated { message: notice });
        }

        let user_msg = self.store.append_message(
            thread_id,
            MessageRole::User,
            Some(thread.harness),
            prompt,
            Some(&turn_id),
            MessageStatus::Complete,
        )?;
        self.emit(DaemonEvent::MessageCreated { message: user_msg });

        if messages_before.is_empty() {
            let short: String = prompt
                .lines()
                .next()
                .unwrap_or(prompt)
                .trim()
                .chars()
                .take(64)
                .collect();
            if !short.is_empty() {
                thread.title = short;
            }
        }

        let assistant_msg = self.store.append_message(
            thread_id,
            MessageRole::Assistant,
            Some(thread.harness),
            "",
            Some(&turn_id),
            MessageStatus::Streaming,
        )?;
        self.emit(DaemonEvent::MessageCreated {
            message: assistant_msg.clone(),
        });

        thread.status = ThreadStatus::Running;
        thread.active_turn_id = Some(turn_id.clone());
        thread.interrupted = true;
        thread = self.store.save_thread(&thread)?;
        self.emit(DaemonEvent::ThreadUpdated {
            thread: thread.clone(),
        });

        let (steer_tx, steer_rx) = mpsc::unbounded_channel();
        let (cancel_tx, cancel_rx) = watch::channel(false);
        let pending_steers = Arc::new(Mutex::new(HashMap::new()));
        let approvals = Arc::new(Mutex::new(HashMap::new()));

        let active = Arc::new(ActiveTurn {
            steer_tx,
            cancel_tx,
            pending_steers: pending_steers.clone(),
            approvals: approvals.clone(),
        });
        self.active_turns
            .lock()
            .unwrap()
            .insert(thread_id.to_string(), active);

        let effective_prompt = match &handoff {
            Some(packet) => format!("{}\n\nCurrent request:\n{prompt}", packet.summary_markdown),
            None => prompt.to_string(),
        };

        let agent_home = agent_home_dir(&self.config, thread.harness, scope_base, false)?;

        let turn_req = TurnRequest {
            harness: thread.harness,
            executable: exe,
            args: profile.args.unwrap_or_default(),
            cwd: PathBuf::from(&thread.cwd),
            agent_home,
            base_url: effective_base_url,
            api_key: effective_key,
            mcp_url: self.mcp_url(),
            model: thread.model.clone(),
            effort: thread.effort,
            mode: thread.mode,
            aside: false,
            resume_session_id: existing_session
                .as_ref()
                .map(|s| s.native_session_id.clone()),
            prompt: effective_prompt,
            instructions: None,
        };

        let sink = Arc::new(OrchestratorSink {
            orch: self.clone(),
            thread_id: thread_id.to_string(),
            turn_id: turn_id.clone(),
            harness: thread.harness,
            mode: thread.mode,
            scope_key: expected_scope.clone(),
            model: thread.model.clone(),
            effort: thread.effort,
            assistant_msg_id: assistant_msg.id.clone(),
            accumulated: Arc::new(Mutex::new(String::new())),
            native_session_id: Arc::new(Mutex::new(
                existing_session
                    .as_ref()
                    .map(|s| s.native_session_id.clone()),
            )),
            pending_steers: pending_steers.clone(),
            approvals: approvals.clone(),
        });

        let outcome = self
            .driver
            .run_turn(turn_req, sink.clone(), steer_rx, cancel_rx)
            .await;

        self.active_turns.lock().unwrap().remove(thread_id);

        // Mark unacknowledged steers as Undelivered
        {
            let leftover: Vec<String> = pending_steers
                .lock()
                .unwrap()
                .drain()
                .map(|(k, _)| k)
                .collect();
            if !leftover.is_empty() {
                for sid in leftover {
                    let _ = self
                        .store
                        .update_pending_status(&sid, PendingStatus::Undelivered);
                }
                let _ = self.broadcast_pending(thread_id);
            }
        }

        // Capture LatestTurn diff snapshot & update Datalog cross-worktree overlap facts
        if let Ok((patch, touched)) = vcs::snapshot_uncommitted_patch(Path::new(&thread.cwd)).await
        {
            let _ = self
                .store
                .save_turn_diff(thread_id, &turn_id, &patch, &touched);
            if let Ok(overlaps) = self.symbolic.replace_thread_files(thread_id, touched)
                && !overlaps.is_empty()
            {
                self.emit(DaemonEvent::FileOverlapDetected { overlaps });
            }
        }

        let _ = self.symbolic.run_hook("after-turn", &hook_ctx);
        let _ = self.plugins.fire_hook("after-turn", &hook_ctx);

        let mut final_thread = self.store.get_thread(thread_id)?.unwrap_or(thread);
        final_thread.active_turn_id = None;

        match outcome {
            Ok(out) => {
                let final_text = if out.text.is_empty() {
                    sink.accumulated.lock().unwrap().clone()
                } else {
                    out.text
                };
                let msg_status = if out.interrupted {
                    MessageStatus::Interrupted
                } else {
                    MessageStatus::Complete
                };
                let updated_msg =
                    self.store
                        .update_message(&assistant_msg.id, &final_text, msg_status)?;
                self.emit(DaemonEvent::MessageUpdated {
                    message: updated_msg,
                });

                if let Some(ref usage) = out.usage {
                    final_thread.usage.add(usage);
                }
                final_thread.status = ThreadStatus::Idle;
                final_thread.interrupted = out.interrupted;
                final_thread = self.store.save_thread(&final_thread)?;
                self.emit(DaemonEvent::ThreadUpdated {
                    thread: final_thread.clone(),
                });

                let sid = if !out.session_id.is_empty() {
                    Some(out.session_id)
                } else {
                    sink.native_session_id.lock().unwrap().clone()
                };
                if let Some(native_id) = sid {
                    let through = if out.interrupted {
                        existing_session.map(|s| s.through_seq).unwrap_or(0)
                    } else {
                        self.store.latest_message_seq(thread_id)?
                    };
                    let _ = self.store.upsert_native_session(&NativeSession {
                        thread_id: thread_id.to_string(),
                        harness: final_thread.harness,
                        scope_key: expected_scope,
                        native_session_id: native_id,
                        through_seq: through,
                        model: final_thread.model.clone(),
                        effort: final_thread.effort,
                        updated_at: now_ms(),
                    });
                }
                Ok(out.interrupted)
            }
            Err(err) => {
                let partial = sink.accumulated.lock().unwrap().clone();
                let content = if partial.is_empty() {
                    format!("Error: {err}")
                } else {
                    format!("{partial}\n\n[Error: {err}]")
                };
                let updated_msg =
                    self.store
                        .update_message(&assistant_msg.id, &content, MessageStatus::Error)?;
                self.emit(DaemonEvent::MessageUpdated {
                    message: updated_msg,
                });

                final_thread.status = ThreadStatus::Error;
                final_thread.interrupted = true;
                let saved = self.store.save_thread(&final_thread)?;
                self.emit(DaemonEvent::ThreadUpdated { thread: saved });
                Ok(true)
            }
        }
    }
}
