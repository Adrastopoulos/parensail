use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use tokio::sync::oneshot;
use trimarun_protocol::{
    ApprovalRequest, ApprovalStatus, ContextUsage, DaemonEvent, EffortLevel, HarnessId,
    MessageRole, MessageStatus, NativeSession, PendingStatus, PermissionMode, PolicyVerdict,
    ThreadStatus, ToolCall, ToolStatus,
};
use uuid::Uuid;

use super::Orchestrator;
use super::policy_engine::evaluate_tool_policy;
use crate::harnesses::{ApprovalPrompt, ToolEvent, TurnSink};
use crate::storage::now_ms;

pub(crate) struct OrchestratorSink {
    pub orch: Orchestrator,
    pub thread_id: String,
    pub turn_id: String,
    pub harness: HarnessId,
    pub mode: PermissionMode,
    pub scope_key: String,
    pub model: String,
    pub effort: Option<EffortLevel>,
    pub assistant_msg_id: String,
    pub accumulated: Arc<Mutex<String>>,
    pub native_session_id: Arc<Mutex<Option<String>>>,
    pub pending_steers: Arc<Mutex<HashMap<String, String>>>,
    pub approvals: Arc<Mutex<HashMap<String, oneshot::Sender<bool>>>>,
}

impl TurnSink for OrchestratorSink {
    fn on_session_id(&self, session_id: String) {
        if session_id.is_empty() {
            return;
        }
        *self.native_session_id.lock().unwrap() = Some(session_id.clone());
        let existing_through = self
            .orch
            .store
            .get_native_session(&self.thread_id, self.harness)
            .ok()
            .flatten()
            .map(|s| s.through_seq)
            .unwrap_or(0);
        let _ = self.orch.store.upsert_native_session(&NativeSession {
            thread_id: self.thread_id.clone(),
            harness: self.harness,
            scope_key: self.scope_key.clone(),
            native_session_id: session_id,
            through_seq: existing_through,
            model: self.model.clone(),
            effort: self.effort,
            updated_at: now_ms(),
        });
    }

    fn on_delta(&self, delta: String) {
        if delta.is_empty() {
            return;
        }
        self.accumulated.lock().unwrap().push_str(&delta);
        self.orch.emit(DaemonEvent::MessageDelta {
            thread_id: self.thread_id.clone(),
            message_id: self.assistant_msg_id.clone(),
            delta,
        });
    }

    fn on_status(&self, text: String) {
        self.orch.emit(DaemonEvent::StatusText {
            thread_id: self.thread_id.clone(),
            text,
        });
    }

    fn on_tool(&self, event: ToolEvent) {
        let finished_at = if event.status == ToolStatus::Running {
            None
        } else {
            Some(now_ms())
        };
        let tc = ToolCall {
            id: event.id,
            thread_id: self.thread_id.clone(),
            turn_id: self.turn_id.clone(),
            harness: self.harness,
            name: event.name,
            title: event.title,
            status: event.status,
            input_summary: event.input_summary,
            output_summary: event.output_summary,
            started_at: now_ms(),
            finished_at,
        };
        if let Ok(saved) = self.orch.store.upsert_tool_call(&tc) {
            self.orch
                .emit(DaemonEvent::ToolUpdated { tool_call: saved });
        }
    }

    fn on_context(&self, context: ContextUsage) {
        if let Ok(Some(mut thread)) = self.orch.store.get_thread(&self.thread_id) {
            thread.context = Some(context);
            if let Ok(saved) = self.orch.store.save_thread(&thread) {
                self.orch.emit(DaemonEvent::ThreadUpdated { thread: saved });
            }
        }
    }

    fn on_steer_delivered(&self, steer_id: String) {
        let text = self.pending_steers.lock().unwrap().remove(&steer_id);
        let _ = self
            .orch
            .store
            .update_pending_status(&steer_id, PendingStatus::Delivered);
        if let Some(body) = text
            && let Ok(msg) = self.orch.store.append_message(
                &self.thread_id,
                MessageRole::User,
                Some(self.harness),
                &body,
                Some(&self.turn_id),
                MessageStatus::Complete,
            )
        {
            self.orch.emit(DaemonEvent::MessageCreated { message: msg });
        }
        let _ = self.orch.broadcast_pending(&self.thread_id);
    }

    fn request_approval(
        &self,
        prompt: ApprovalPrompt,
    ) -> std::pin::Pin<Box<dyn std::future::Future<Output = bool> + Send + '_>> {
        Box::pin(async move {
            let decision = evaluate_tool_policy(
                self.mode,
                self.harness,
                prompt.kind,
                &prompt.tool_name,
                &prompt.detail,
                &self.orch.symbolic,
            );
            match decision.verdict {
                PolicyVerdict::Allow => return true,
                PolicyVerdict::Deny => return false,
                PolicyVerdict::Prompt => {}
            }

            let approval_id = Uuid::new_v4().to_string();
            let req = ApprovalRequest {
                id: approval_id.clone(),
                thread_id: self.thread_id.clone(),
                turn_id: self.turn_id.clone(),
                harness: self.harness,
                kind: prompt.kind,
                title: prompt.title,
                detail: prompt.detail,
                cwd: prompt.cwd,
                status: ApprovalStatus::Pending,
                created_at: now_ms(),
            };
            let (tx, rx) = oneshot::channel();
            self.approvals
                .lock()
                .unwrap()
                .insert(approval_id.clone(), tx);
            if let Ok(saved) = self.orch.store.create_approval(&req) {
                self.orch
                    .emit(DaemonEvent::ApprovalCreated { approval: saved });
            }
            if let Ok(Some(mut thread)) = self.orch.store.get_thread(&self.thread_id) {
                thread.status = ThreadStatus::WaitingApproval;
                if let Ok(saved) = self.orch.store.save_thread(&thread) {
                    self.orch.emit(DaemonEvent::ThreadUpdated { thread: saved });
                }
            }
            rx.await.unwrap_or(false)
        })
    }
}
