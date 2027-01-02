use std::path::PathBuf;
use std::sync::Arc;

use anyhow::{Result, anyhow};
use tokio::sync::{mpsc, watch};
use trimarun_protocol::{
    AsideEntry, AsideStatus, ContextUsage, DaemonEvent, HarnessId, PermissionMode, Thread,
};
use uuid::Uuid;

use super::Orchestrator;
use super::handoff_builder::build_handoff_packet;
use crate::harnesses::{
    ApprovalPrompt, ToolEvent, TurnRequest, TurnSink, agent_home_dir, resolve_harness_profile,
};
use crate::storage::now_ms;

impl Orchestrator {
    pub async fn ask_aside(
        &self,
        thread_id: &str,
        question: String,
        harness: Option<HarnessId>,
        model: Option<String>,
    ) -> Result<AsideEntry> {
        let q = question.trim().to_string();
        if q.is_empty() {
            return Err(anyhow!("aside question cannot be empty"));
        }
        let thread = self
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;
        let chosen_harness = harness.unwrap_or(thread.harness);
        let chosen_model = model.unwrap_or_else(|| {
            if chosen_harness == thread.harness {
                thread.model.clone()
            } else {
                self.config
                    .profile(chosen_harness)
                    .model
                    .unwrap_or_else(|| "default".to_string())
            }
        });

        let aside = AsideEntry {
            id: Uuid::new_v4().to_string(),
            thread_id: thread_id.to_string(),
            harness: chosen_harness,
            model: chosen_model,
            question: q,
            answer: String::new(),
            status: AsideStatus::Running,
            error: None,
            created_at: now_ms(),
            finished_at: None,
        };
        self.store.upsert_aside(&aside)?;
        self.emit(DaemonEvent::AsideUpdated {
            aside: aside.clone(),
        });

        let orch = self.clone();
        let aside_clone = aside.clone();
        tokio::spawn(async move {
            orch.run_aside_task(thread, aside_clone).await;
        });

        Ok(aside)
    }

    async fn run_aside_task(&self, thread: Thread, mut aside: AsideEntry) {
        let res: Result<String> = async {
            let (exe, profile, _) = resolve_harness_profile(&self.config, aside.harness)?;
            let (effective_base_url, effective_key) =
                self.resolve_effective_base_url(aside.harness, &profile).await?;
            let agent_home =
                agent_home_dir(&self.config, aside.harness, effective_base_url.as_deref(), true)?;
            let messages = self.store.list_messages(&thread.id)?;
            let tools = self.store.list_tool_calls(&thread.id)?;
            let native_session = self.store.get_native_session(&thread.id, aside.harness)?;
            let handoff = build_handoff_packet(
                &thread,
                Some(thread.harness),
                aside.harness,
                &messages,
                &tools,
                native_session.as_ref(),
                true,
            )
            .await;

            let prompt = match handoff {
                Some(h) => format!(
                    "{}\n\nAnswer only this side question concisely. Do not edit files or run mutating commands.\nQuestion: {}",
                    h.summary_markdown, aside.question
                ),
                None => format!(
                    "Answer this side question concisely without making any workspace changes:\n{}",
                    aside.question
                ),
            };

            let req = TurnRequest {
                harness: aside.harness,
                executable: exe,
                args: profile.args.unwrap_or_default(),
                cwd: PathBuf::from(&thread.cwd),
                agent_home,
                base_url: effective_base_url,
                api_key: effective_key,
                mcp_url: None,
                model: aside.model.clone(),
                effort: None,
                mode: PermissionMode::ReadOnly,
                aside: true,
                resume_session_id: None,
                prompt,
                instructions: Some(
                    "Read-only side question. Answer concisely without modifying files.".to_string(),
                ),
            };

            let (_steer_tx, steer_rx) = mpsc::unbounded_channel();
            let (_cancel_tx, cancel_rx) = watch::channel(false);
            let sink = Arc::new(AsideSink);
            let outcome = self.driver.run_turn(req, sink, steer_rx, cancel_rx).await?;
            Ok(outcome.text)
        }
        .await;

        aside.finished_at = Some(now_ms());
        match res {
            Ok(text) => {
                aside.answer = text;
                aside.status = AsideStatus::Complete;
            }
            Err(err) => {
                aside.status = AsideStatus::Error;
                aside.error = Some(err.to_string());
            }
        }
        let _ = self.store.upsert_aside(&aside);
        self.emit(DaemonEvent::AsideUpdated { aside });
    }
}

struct AsideSink;

impl TurnSink for AsideSink {
    fn on_session_id(&self, _session_id: String) {}
    fn on_delta(&self, _delta: String) {}
    fn on_status(&self, _text: String) {}
    fn on_tool(&self, _event: ToolEvent) {}
    fn on_context(&self, _context: ContextUsage) {}
    fn on_steer_delivered(&self, _steer_id: String) {}
    fn request_approval(
        &self,
        _prompt: ApprovalPrompt,
    ) -> std::pin::Pin<Box<dyn std::future::Future<Output = bool> + Send + '_>> {
        Box::pin(async { false })
    }
}
