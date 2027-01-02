use anyhow::{Result, anyhow};
use trimarun_protocol::{
    ApprovalStatus, DaemonEvent, MidTurnAction, PendingInput, PendingKind, PendingStatus,
};
use uuid::Uuid;

use super::Orchestrator;
use crate::harnesses::SteerCommand;

impl Orchestrator {
    pub async fn send_message(
        &self,
        thread_id: &str,
        text: String,
        action: MidTurnAction,
    ) -> Result<Option<PendingInput>> {
        let trimmed = text.trim();
        if trimmed.is_empty() {
            return Err(anyhow!("message cannot be empty"));
        }
        let _thread = self
            .store
            .get_thread(thread_id)?
            .ok_or_else(|| anyhow!("thread not found: {thread_id}"))?;

        let active = self.active_turns.lock().unwrap().get(thread_id).cloned();
        if let Some(active_turn) = active {
            let pending_id = Uuid::new_v4().to_string();
            match action {
                MidTurnAction::Steer => {
                    let pending = self.store.create_pending_input(
                        &pending_id,
                        thread_id,
                        PendingKind::Steer,
                        trimmed,
                        PendingStatus::Sent,
                    )?;
                    active_turn
                        .pending_steers
                        .lock()
                        .unwrap()
                        .insert(pending_id.clone(), trimmed.to_string());
                    let _ = active_turn.steer_tx.send(SteerCommand {
                        id: pending_id,
                        text: trimmed.to_string(),
                    });
                    self.broadcast_pending(thread_id)?;
                    return Ok(Some(pending));
                }
                MidTurnAction::Queue | MidTurnAction::Send => {
                    let pending = self.store.create_pending_input(
                        &pending_id,
                        thread_id,
                        PendingKind::Queue,
                        trimmed,
                        PendingStatus::Queued,
                    )?;
                    self.broadcast_pending(thread_id)?;
                    return Ok(Some(pending));
                }
            }
        }

        let orch = self.clone();
        let tid = thread_id.to_string();
        let prompt = trimmed.to_string();
        tokio::spawn(async move {
            if let Err(err) = orch.execute_turn_loop(&tid, prompt).await {
                tracing::error!(thread_id = %tid, "turn failed: {err:#}");
            }
        });
        Ok(None)
    }

    pub fn cancel_pending(&self, thread_id: &str, pending_id: &str) -> Result<()> {
        self.store.delete_pending_input(pending_id)?;
        self.broadcast_pending(thread_id)?;
        Ok(())
    }

    pub fn stop_turn(&self, thread_id: &str) -> Result<bool> {
        let active = self.active_turns.lock().unwrap().get(thread_id).cloned();
        if let Some(turn) = active {
            let _ = turn.cancel_tx.send(true);
            let mut approvals = turn.approvals.lock().unwrap();
            for (aid, tx) in approvals.drain() {
                let _ = tx.send(false);
                if let Ok(Some(updated)) = self
                    .store
                    .update_approval_status(&aid, ApprovalStatus::Cancelled)
                {
                    self.emit(DaemonEvent::ApprovalResolved { approval: updated });
                }
            }
            return Ok(true);
        }
        Ok(false)
    }

    pub(crate) fn broadcast_pending(&self, thread_id: &str) -> Result<()> {
        let pending_inputs = self.store.list_pending_inputs(thread_id)?;
        self.emit(DaemonEvent::PendingUpdated {
            thread_id: thread_id.to_string(),
            pending_inputs,
        });
        Ok(())
    }
}
