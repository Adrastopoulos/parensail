use anyhow::{Result, anyhow};
use trimarun_protocol::{ApprovalRequest, ApprovalStatus, DaemonEvent, ThreadStatus};

use super::Orchestrator;

impl Orchestrator {
    pub fn resolve_approval(
        &self,
        thread_id: &str,
        approval_id: &str,
        allow: bool,
    ) -> Result<ApprovalRequest> {
        let active = self.active_turns.lock().unwrap().get(thread_id).cloned();
        if let Some(turn) = active
            && let Some(tx) = turn.approvals.lock().unwrap().remove(approval_id)
        {
            let _ = tx.send(allow);
        }
        let status = if allow {
            ApprovalStatus::Approved
        } else {
            ApprovalStatus::Declined
        };
        let updated = self
            .store
            .update_approval_status(approval_id, status)?
            .ok_or_else(|| anyhow!("approval not found: {approval_id}"))?;
        self.emit(DaemonEvent::ApprovalResolved {
            approval: updated.clone(),
        });
        if let Some(mut thread) = self.store.get_thread(thread_id)?
            && thread.status == ThreadStatus::WaitingApproval
        {
            thread.status = ThreadStatus::Running;
            let saved = self.store.save_thread(&thread)?;
            self.emit(DaemonEvent::ThreadUpdated { thread: saved });
        }
        Ok(updated)
    }
}
